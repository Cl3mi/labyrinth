### Task 6: App stack – game containers behind Traefik (D13)

**Files:** Create `deploy/app/compose.yml`, `deploy/app/traefik/traefik.yml`, `deploy/app/traefik/dynamic.yml`, `deploy/envs/{local,staging,prod}.json`, `deploy/scripts/render_env.py`, `deploy/scripts/test_render_env.py`, `tests/security/compose_audit.py`, `tests/security/test_compose_audit.py`, `deploy/local/compose.override.yml`, `deploy/local/README.md`, `tests/levels/stack.sh`. Modify `tests/debug/collect.sh` (Traefik routers, fake lobby).

**Interfaces:**
- **`deploy/local/compose.override.yml`:**
  - Traefik on the `labyrinth` bridge network, game ports published on `127.0.0.1`
    and the laptop's LAN IP (Docker Desktop on Windows and macOS doesn't do
    `network_mode: host` like Linux);
  - the Traefik API on `127.0.0.1:8088` for `collect.sh`;
  - the fake lobby on port 8080 (`--allow-inject`);
  - `LOGGING_LEVEL_LABYRINTH_SERVER=INFO`.

  Until Task 7 the game containers use the built-in in-memory database, and DB
  checks join the level in Task 7. Scripts need Linux or WSL2.
- **`deploy/envs/<env>.json`:** `public_ip`, `internal_ip`, `base_port` (prod 9082,
  staging 9182, local 9082), `instance_count` (10/1/2), `name_prefix`,
  `instance_prefix`, `db_host` (`10.1.2.21` prod, `postgres` staging/local). No
  secrets.
- **`render_env(env: str, role: str, digest: str, values: dict, secrets: dict[str, str]) -> str`**
  with role in `{"app", "db", "ops"}`:
  - app: `IMAGE` (`…@sha256:…`), `INSTANCE_COUNT`, `GAME_PORT_1..10`
    (`base_port + i - 1`), `SERVER_PUBLICHOST`, `SERVER_NAME_PREFIX`,
    `INSTANCE_PREFIX`, `DB_URL`, `DB_APP_PASSWORD`, `MANAGEMENT_API_URL`,
    `VM_IP`;
  - db: `DB_OWNER_PASSWORD`, `DB_APP_PASSWORD`, `S3_ACCESS_KEY`, `S3_SECRET_KEY`,
    `BACKUP_ENV`, `VM_IP`;
  - ops: `NTFY_TOPIC`, `GRAFANA_ADMIN_USER`, `GRAFANA_ADMIN_PASSWORD`.
  - A missing secret raises `KeyError`; values are quoted; only the role's keys
    appear.
- **`compose.yml`:**
  - **traefik** (`network_mode: host`):
    - entry points `game1..game10` on `${GAME_PORT_N}`;
    - a metrics entry point on `${VM_IP}:8899`;
    - docker provider `exposedByDefault: false` on network `labyrinth`;
    - file provider for `dynamic.yml` (`per-ip`: `inFlightReq`; `handshake-rate`:
      `rateLimit`; values from Global Constraints);
    - access log JSON with the client fields dropped.
  - **game-1..game-10** (YAML anchor):
    - network `labyrinth`, no `ports`;
    - labels: router `PathPrefix(`/game`)` on entry point `gameN` → service port
      `${GAME_PORT_N}`, both middlewares;
    - App values and security baseline from Global Constraints.
  - Only `game-1..INSTANCE_COUNT` are ever started.
- **`compose_audit.py <compose files…>`** exits 1 unless every service has:
  - `cap_drop: [ALL]`, `no-new-privileges`, a memory limit;
  - no Docker socket mount (except `cadvisor`, read-only);
  - no `ports` entry that isn't `127.0.0.1:`;
  - `network_mode: host` only for the allowlist (traefik, node-exporter, cadvisor,
    postgres on db-prod, postgres-exporter, loki, grafana).

- [ ] **Step 1: Spike first** (time-box 1 h; results into CHANGELOG):
  - Traefik HTTP routers proxy the game WebSocket (`protocol_smoke.py` through
    Traefik).
  - **F-09:** an idle client for 5 min in the lobby and in a game, with the
    default `readTimeout`, then with `10s`. Choose the value that doesn't drop
    upgraded connections.
  - **S-19:** one IP opening connections on `game1` and `game2`. Is the
    `inFlightReq` counter per router or global?

  Evidence `F-09`, `S-19`.
- [ ] **Step 2: Tests:**
  - `render_env`: prod port 10 = `9091`; staging port 1 = `9182`; staging DB host
    `postgres`; missing `DB_APP_PASSWORD` → `KeyError`; a db role output contains
    no `IMAGE`; values with `$` or spaces are quoted.
  - `compose_audit`: one fixture per rule fails; the real files pass.
- [ ] **Step 3–4:** fail → implement → pass.
- [ ] **Step 5: Verify:**
  - `docker compose --env-file <rendered> -f deploy/app/compose.yml config` for all envs;
  - `compose_audit.py deploy/**/compose.yml` → PASS;
  - **ST-00 through Traefik:** `docker kill game-1` → routable via Traefik again in < 12 s;
  - `tests/levels/stack.sh` with the stack checks from Build loop; `tests/check.sh stack` → PASS;
  - **real client** (manual, 5 min): lobby URL `http://<laptop LAN IP>:8080` → `Team02 Local #1` listed → two clients join, start, one turn each.
- [ ] **Step 6: Commit** `"App stack: game containers behind Traefik with per-IP limits"`

