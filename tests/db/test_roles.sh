#!/usr/bin/env bash
# test_roles.sh: the role split of the DB stack. A fresh Postgres from deploy/db
# (roles from init/01-roles.sh), migrated by migrate.sh as labyrinth_owner; then:
#   - labyrinth_app can SELECT, INSERT, UPDATE, DELETE on the game tables;
#   - labyrinth_app cannot DROP, CREATE or ALTER a table, nor write the migration
#     history (SQLSTATE 42501, insufficient privilege);
#   - the superuser cannot log in over TCP (pg_hba);
#   - the game image as labyrinth_app with SPRING_FLYWAY_ENABLED=false against the
#     migrated DB passes protocol_smoke.py (lobby and a full game, recorded).
# Containers: s2t-dbr-* (removed on exit; with KEEP_ON_FAIL=1 a failed run keeps
# the database for tests/debug/collect.sh). Never prints a password.
# shellcheck source-path=SCRIPTDIR source=../lib/common.sh source=../lib/container.sh source=../lib/db_assert.sh source=../lib/dbstack.sh
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
source "$HERE/../lib/common.sh"
source "$HERE/../lib/container.sh"
source "$HERE/../lib/db_assert.sh"
source "$HERE/../lib/dbstack.sh"

P=dbr
# shellcheck disable=SC2034 # read by ct_game_run and ct_smoke (container.sh)
GAME_PORT=${ROLES_GAME_PORT:-19182}
export DB_ASSERT_PG="s2t-$P-pg" DB_ASSERT_USER=postgres

cleanup() {
  local rc=$?
  docker rm -f "s2t-$P-game" "s2t-$P-lobby" >/dev/null 2>&1 || true
  if [ "$rc" -eq 0 ] || [ "${KEEP_ON_FAIL:-0}" != 1 ]; then dbs_down "$P"; fi
  exit "$rc"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

# expect_denied <what> <sql>: the statement fails with SQLSTATE 42501.
expect_denied() {
  local out
  if out=$(psql_as labyrinth_app <<<"$2" 2>&1); then
    printf 'expected %s as labyrinth_app = [denied 42501], actual [succeeded]\n' "$1" >&2
    return 1
  fi
  grep -q '42501' <<<"$out" || {
    printf 'expected %s as labyrinth_app = [denied 42501], actual [%s]\n' "$1" "$out" >&2
    return 1
  }
  echo "denied: $1 ($(grep -o 'ERROR: .*' <<<"$out" | head -1))"
}

echo "== DB stack up, migration job"
dbs_up "$P"
dbs_migrate
expect_eq "applied migrations" "1 2 3" \
  "$(psql_as labyrinth_owner <<<"SELECT string_agg(version, ' ' ORDER BY installed_rank) FROM flyway_schema_history WHERE success;")"
expect_eq "owner of table game" labyrinth_owner \
  "$(psql_as labyrinth_owner <<<"SELECT tableowner FROM pg_tables WHERE schemaname = 'public' AND tablename = 'game';")"

echo "== labyrinth_app: DML"
gid=$(cat /proc/sys/kernel/random/uuid)
expect_eq "DML as labyrinth_app" "INSERT 1|SELECT 1|UPDATE 1|DELETE 1" "$(psql_as labyrinth_app -v gid="$gid" <<'SQL' | paste -sd'|'
INSERT INTO game (id, instance_id, server_name, status, started_at, board_width, board_height,
                  treasure_card_count, bonus_count, turn_time_s, game_duration_s, player_count)
VALUES (:'gid', 'roles-test', 'roles test', 'IN_GAME', now(), 7, 7, 24, 0, 60, 1800, 2);
SELECT 'INSERT ' || count(*) FROM game WHERE id = :'gid';
INSERT INTO game_snapshot (game_id, version, updated_at, state) VALUES (:'gid', 1, now(), '{}');
UPDATE game_snapshot SET version = 2 WHERE game_id = :'gid';
SELECT 'SELECT ' || count(*) FROM game_snapshot WHERE game_id = :'gid' AND version = 2;
WITH u AS (UPDATE game SET status = 'ABORTED', ended_at = now() WHERE id = :'gid' RETURNING 1)
SELECT 'UPDATE ' || count(*) FROM u;
DELETE FROM game_snapshot WHERE game_id = :'gid';
WITH d AS (DELETE FROM game WHERE id = :'gid' RETURNING 1) SELECT 'DELETE ' || count(*) FROM d;
SQL
)"

echo "== labyrinth_app: no DDL"
expect_denied "DROP TABLE game" "DROP TABLE game;"
expect_denied "CREATE TABLE x" "CREATE TABLE x (id int);"
expect_denied "ALTER TABLE game" "ALTER TABLE game ADD COLUMN x int;"
expect_denied "TRUNCATE game_snapshot" "TRUNCATE game_snapshot;"
expect_denied "DELETE FROM flyway_schema_history" "DELETE FROM flyway_schema_history;"

echo "== pg_hba: no superuser over TCP"
if out=$(docker exec "$DB_CONTAINER" psql -X -h 127.0.0.1 -U postgres -d postgres -c 'select 1' </dev/null 2>&1); then
  echo "expected superuser login over TCP = [rejected], actual [accepted]" >&2
  exit 1
fi
grep -q 'pg_hba.conf rejects\|no pg_hba.conf entry' <<<"$out" \
  || { echo "expected superuser login over TCP = [rejected by pg_hba], actual [$out]" >&2; exit 1; }
echo "rejected: superuser over TCP"

echo "== game image as labyrinth_app, Flyway off"
ct_lobby_up "$P"
PG_USER=labyrinth_app CT_PG_PASSWORD=$DB_APP_PASSWORD SPRING_FLYWAY_ENABLED=false ct_game_run "$P"
expect_eq "health of s2t-$P-game" healthy "$(ct_wait_healthy "s2t-$P-game" 120)"
ct_smoke --name-prefix "smoke-${RUN_ID}-roles" --timeout 30
ct_smoke --game --name-prefix "smoke-${RUN_ID}-roles-g" --timeout 120
assert_latest_game_finished "$GAME_INSTANCE_ID" 2 1
echo "PASS test_roles"
