#!/usr/bin/env bash
# test_maintenance.sh (R-07): the nightly cleanup deploy/db/maintenance.sql on
# seeded rows in a fresh, migrated DB stack (s2t-dbm-*), run twice, as
# labyrinth_owner (as backup.sh runs it). Seed, relative to the run's start t0:
#   f91       FINISHED, ended 91 d ago, 2 results        -> deleted with results
#   f89       FINISHED, ended 89 d ago, 2 results        -> stays
#   a100      ABORTED, ended 100 d ago, 1 result, 1 left-over snapshot -> deleted
#   run25h    IN_GAME, snapshot 25 h old                 -> ABORTED, ended_at = snapshot time, no snapshot
#   nosnap30h IN_GAME, no snapshot, started 30 h ago     -> ABORTED, ended_at = started_at
#   run1m     IN_GAME, snapshot 1 min old                -> untouched
#   guard     IN_GAME, snapshot 1 min old, ended_at 100 d old (never written by
#             the server; only the status filter protects it) -> untouched
# A second run changes nothing. Negative control: the 90-day rule without its
# status filter deletes the guard game, and this check notices.
# Prints statuses and counts only, never snapshot contents.
# shellcheck source-path=SCRIPTDIR source=../lib/common.sh source=../lib/dbstack.sh
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
source "$HERE/../lib/common.sh"
source "$HERE/../lib/dbstack.sh"

P=dbm
MAINTENANCE_SQL="$REPO_ROOT/deploy/db/maintenance.sql"
T0=$(date -u +%Y-%m-%dT%H:%M:%SZ)
TMP=$(mktemp -d)

cleanup() {
  local rc=$?
  rm -rf "$TMP"
  if [ "$rc" -eq 0 ] || [ "${KEEP_ON_FAIL:-0}" != 1 ]; then dbs_down "$P"; fi
  exit "$rc"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

LABELS="('a100'), ('f89'), ('f91'), ('guard'), ('nosnap30h'), ('run1m'), ('run25h')"

seed() {
  psql_as labyrinth_owner -v t0="$T0" <<'SQL'
DELETE FROM game_snapshot; DELETE FROM player_result; DELETE FROM game;
CREATE TEMP TABLE seed (label text, status text, started interval, ended interval,
                        snap interval, results int);
INSERT INTO seed VALUES
  ('f91',       'FINISHED', '91 days 1 hour', '91 days',  NULL,       2),
  ('f89',       'FINISHED', '89 days 1 hour', '89 days',  NULL,       2),
  ('a100',      'ABORTED',  '100 days 1 hour','100 days', '100 days', 1),
  ('run25h',    'IN_GAME',  '26 hours',       NULL,       '25 hours', 0),
  ('nosnap30h', 'IN_GAME',  '30 hours',       NULL,       NULL,       0),
  ('run1m',     'IN_GAME',  '10 minutes',     NULL,       '1 minute', 0),
  ('guard',     'IN_GAME',  '10 minutes',     '100 days', '1 minute', 0);
INSERT INTO game (id, instance_id, server_name, status, started_at, ended_at, board_width,
                  board_height, treasure_card_count, bonus_count, turn_time_s, game_duration_s,
                  player_count)
SELECT md5('r07-' || label)::uuid, 'r07-' || label, 'R-07 seed', status,
       :'t0'::timestamptz - started, :'t0'::timestamptz - ended, 7, 7, 24, 0, 60, 1800, 2
FROM seed;
INSERT INTO player_result (game_id, player_id, is_bot, placement, score, treasures_collected,
                           steps_taken, tiles_pushed, achievements, ended_game)
SELECT md5('r07-' || label)::uuid, md5('r07-' || label || n)::uuid, n = 2, n, 10 - n, 3, 20, 5, '', n = 1
FROM seed, generate_series(1, 3) AS n
WHERE n <= results;
INSERT INTO game_snapshot (game_id, version, updated_at, state)
SELECT md5('r07-' || label)::uuid, 7, :'t0'::timestamptz - snap, '{}'
FROM seed WHERE snap IS NOT NULL;
SQL
}

# One line per seeded game: label, status, what ended_at equals, snapshot and
# result counts.
state() {
  psql_as labyrinth_owner -v t0="$T0" <<SQL
SELECT l.label || ' ' || coalesce(g.status, 'gone') || ' ended=' ||
       CASE WHEN g.id IS NULL THEN '-'
            WHEN g.ended_at IS NULL THEN 'null'
            WHEN g.ended_at = g.started_at THEN 'started_at'
            WHEN g.ended_at = :'t0'::timestamptz - interval '25 hours' THEN 'snapshot_time'
            WHEN g.ended_at = :'t0'::timestamptz - interval '89 days' THEN 'seeded'
            WHEN g.ended_at = :'t0'::timestamptz - interval '100 days' THEN 'seeded'
            ELSE 'other:' || g.ended_at END ||
       ' snapshots=' || (SELECT count(*) FROM game_snapshot s WHERE s.game_id = md5('r07-' || l.label)::uuid) ||
       ' results=' || (SELECT count(*) FROM player_result r WHERE r.game_id = md5('r07-' || l.label)::uuid)
FROM (VALUES $LABELS) AS l(label)
LEFT JOIN game g ON g.id = md5('r07-' || l.label)::uuid
ORDER BY l.label;
SQL
}

# Checksums of all three tables (game_snapshot: md5 of its rows, never the rows).
checksums() {
  fingerprint | cut -d'|' -f1-3
  psql_as labyrinth_owner <<<"SELECT 'game_snapshot_rows|' || md5(coalesce(string_agg(s::text, '|' ORDER BY game_id), '')) FROM game_snapshot s;"
}

EXPECTED="a100 gone ended=- snapshots=0 results=0
f89 FINISHED ended=seeded snapshots=0 results=2
f91 gone ended=- snapshots=0 results=0
guard IN_GAME ended=seeded snapshots=1 results=0
nosnap30h ABORTED ended=started_at snapshots=0 results=0
run1m IN_GAME ended=null snapshots=1 results=0
run25h ABORTED ended=snapshot_time snapshots=0 results=0"

echo "== DB stack up, migration job (t0 $T0)"
dbs_up "$P"
dbs_migrate

echo "== seed"
seed
state

echo "== run 1"
out1=$(psql_as labyrinth_owner <"$MAINTENANCE_SQL")
echo "$out1"
expect_eq "maintenance report, run 1" \
  "maintenance: aborted_stale_snapshot=1 aborted_without_snapshot=1 deleted_expired=2" "$out1"
state | tee "$TMP/state1"
expect_eq "rows after run 1" "$EXPECTED" "$(cat "$TMP/state1")"

echo "== run 2 (idempotent)"
checksums >"$TMP/sum1"
out2=$(psql_as labyrinth_owner <"$MAINTENANCE_SQL")
echo "$out2"
expect_eq "maintenance report, run 2" \
  "maintenance: aborted_stale_snapshot=0 aborted_without_snapshot=0 deleted_expired=0" "$out2"
checksums >"$TMP/sum2"
cat "$TMP/sum2"
expect_eq "table checksums after run 2 (vs run 1)" "$(cat "$TMP/sum1")" "$(cat "$TMP/sum2")"
expect_eq "rows after run 2" "$EXPECTED" "$(state)"

echo "== negative control: 90-day rule without its status filter"
sed "s/status IN ('FINISHED', 'ABORTED')/true/" "$MAINTENANCE_SQL" >"$TMP/mutant.sql"
if cmp -s "$MAINTENANCE_SQL" "$TMP/mutant.sql"; then
  echo "expected the mutation to change maintenance.sql, it did not (status filter not found)" >&2
  exit 1
fi
seed
psql_as labyrinth_owner <"$TMP/mutant.sql"
state | tee "$TMP/state-mutant"
if expect_eq "rows after the mutated cleanup" "$EXPECTED" "$(cat "$TMP/state-mutant")" 2>"$TMP/neg.err"; then
  echo "expected the negative control to be detected (guard game deleted), it was not" >&2
  exit 1
fi
grep -q '^guard gone' "$TMP/state-mutant" \
  || { echo "expected the mutated cleanup to delete the guard game, actual: $(grep '^guard' "$TMP/state-mutant")" >&2; exit 1; }
echo "negative control detected: $(grep '^guard' "$TMP/state-mutant")"
echo "PASS test_maintenance"
