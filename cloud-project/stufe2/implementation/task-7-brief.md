### Task 7: DB stack, roles, migration job, backups (D5, D6)

**Files:** Create `deploy/db/compose.yml`, `deploy/db/compose.staging.yml`, `deploy/db/pg_hba.conf`, `deploy/db/init/01-roles.sh`, `deploy/db/migrate.sh`, `deploy/db/backup/{backup.sh,prune.sh,restore.sh,labyrinth-backup.service,labyrinth-backup.timer,labyrinth-prune.timer,age.pub}`, `tools/restore_from_laptop.sh`, `tools/db_fingerprint.sql`, `deploy/db/maintenance.sql`, `tests/db/test_roles.sh`, `tests/db/test_maintenance.sh`, `tests/backup/test_backup.sh`. Modify `deploy/local/compose.override.yml` (db stack), `tests/levels/stack.sh`, `tests/debug/collect.sh` (row counts, last 5 games)

**Interfaces:**
- **Postgres** `postgres:17.x` (digest), data `/srv/data/postgres`, scram-sha-256,
  `max_connections=40`, `shared_buffers=128MB`.
  - Prod: `network_mode: host`, `listen_addresses=10.1.2.21,127.0.0.1`.
  - Staging: on network `labyrinth`, no listening port outside Docker.
  - `pg_hba`, prod: `labyrinth_app` from `10.1.2.20/32`; `labyrinth_owner` and
    `labyrinth_monitor` from `127.0.0.1/32`; everything else rejected.
  - `pg_hba`, staging: `samenet`.
- **`01-roles.sh`:**
  - creates `labyrinth_owner` (owns DB `labyrinth`), `labyrinth_app` and
    `labyrinth_monitor` (`pg_monitor`);
  - `ALTER DEFAULT PRIVILEGES FOR ROLE labyrinth_owner IN SCHEMA public GRANT SELECT, INSERT, UPDATE, DELETE ON TABLES TO labyrinth_app`;
  - grants `USAGE` on schema `public`;
  - passwords from env, never echoed.
- **`migrate.sh <env>`:** `flyway/flyway` (same major.minor as `flyway-core` in
  `./mvnw dependency:tree`), password via `FLYWAY_PASSWORD`, migrations = the
  server's `db/migration` directory (copied by `deploy.sh`), user
  `labyrinth_owner`. Exit ≠ 0 on failure.
- **`backup.sh <env>`:**
  0. `maintenance.sql` via `psql -U labyrinth_owner`; logs the counts it changed
     (no names).
  1. `pg_dump -Fc --exclude-table-data=game_snapshot` via `docker exec`; abort if
     < 1 KiB.
  2. `age -r "$(cat age.pub)"`.
  3. `aws s3 cp` (`amazon/aws-cli` image, `--endpoint-url https://s3.cloud.dibse.at`)
     to `team02-backups/<env>/<UTC>.dump.age`.
  4. `aws s3api head-object` size check.
  5. Write `labyrinth_backup_last_success_timestamp_seconds{env}` and
     `labyrinth_backup_size_bytes{env}` to the textfile directory (atomic).
  6. No deletes.
- **`maintenance.sql`:** one transaction, idempotent:
  1. `IN_GAME` games whose snapshot `updated_at` is older than 24 h → `ABORTED` with
     `ended_at` = that time; `IN_GAME` games without a snapshot and `started_at` older
     than 24 h → `ABORTED` with `ended_at` = `started_at`; their snapshots deleted;
  2. `FINISHED`/`ABORTED` games with `ended_at` older than 90 days → their
     `game_snapshot` and `player_result` rows deleted, then the `game` row;
  3. reports the number of games per rule.
- **`prune.sh <env>`:** deletes object versions older than 14 days by
  `--version-id`; logs refusals (lock not yet expired) without failing.
- **`restore.sh <env> -`:** reads a plaintext custom-format dump from stdin →
  `pg_restore --clean --if-exists --single-transaction -U labyrinth_owner -d labyrinth`.
- **`tools/restore_from_laptop.sh <env> <object|latest> <age-key-file> <ssh-host>`:**
  download → `age -d` → `ssh <ssh-host> 'sudo -u deploy …/restore.sh <env> -'`.
  The key never leaves the laptop.
- **`db_fingerprint.sql`:** one row per table (`game`, `player_result`): `count(*)`
  and `md5(string_agg(t::text, '|' ORDER BY <pk>))`, plus `count(*)` of
  `game_snapshot` (0 after a restore).
- **Script hygiene:** all scripts `shellcheck` clean, `set -euo pipefail`, no secret
  echoed.

- [ ] **Step 1: Tests:**
  - `test_roles.sh` (local Postgres container + `migrate.sh`):
    - `labyrinth_app` can `SELECT/INSERT/UPDATE/DELETE`;
    - `DROP TABLE game`, `CREATE TABLE x` and `ALTER TABLE game` → permission denied;
    - the server image with `SPRING_FLYWAY_ENABLED=false` against the migrated DB
      passes `protocol_smoke.py`.
  - `test_backup.sh` (local Postgres + local RustFS container with Object Lock
    COMPLIANCE 14 d):
    - rows → backup → fingerprint → drop table → `restore_from_laptop.sh` (local
      ssh replaced by a pipe) → fingerprint equal;
    - empty DB → exit ≠ 0 and the metric file unchanged;
    - corrupted ciphertext → `age` fails, restore not invoked, DB untouched;
    - `grep` for the DB password over all output → no hit.
  - `test_maintenance.sh` (R-07): seed the rows from the catalogue row, run
    `maintenance.sql` twice, check each row; negative control as in the catalogue.
  - `test_backup.sh`, dump scope (R-08):
    - `pg_restore -l` of the dump lists `TABLE public game_snapshot` and no
      `TABLE DATA public game_snapshot`;
    - after the restore `game_snapshot` is empty, and the server image started with
      the seeded game's instance ID logs `Marking orphaned game` and the game is
      `ABORTED`;
    - negative control: a dump without the exclude has the data entry.
  - **S-18 local:** delete by version ID → AccessDenied; with
    `--bypass-governance-retention` → AccessDenied; a plain delete creates a
    delete marker and the version stays.
  - **S-18 negative control:** a governance-mode bucket lets the bypass succeed.
- [ ] **Step 2–4:** fail → implement → pass. If local RustFS ignores COMPLIANCE, stop and report back. The design depends on it.
- [ ] **Step 4b: Level `stack`.** The db stack joins the local override (game containers with `SPRING_FLYWAY_ENABLED=false` after the migration job). Add to `tests/levels/stack.sh`: migration job, `test_roles.sh`, `test_maintenance.sh`, `test_backup.sh`, and `--game` followed by `assert_latest_game_finished`. `tests/check.sh stack` → PASS.
- [ ] **Step 5: Commit** `"DB stack: role split, migration job, nightly cleanup, encrypted backups with Object Lock"`

