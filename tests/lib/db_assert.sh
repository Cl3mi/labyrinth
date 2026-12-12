#!/usr/bin/env bash
# Database assertions, run with psql inside the Postgres container.
#   DB_ASSERT_PG    container (default s2t-img-pg)
#   DB_ASSERT_WAIT  seconds to wait for the expected state (default 10): the server
#                   writes game records asynchronously, so a check polls until the
#                   state matches or the time is up, then names expected and actual.
# Never prints game_snapshot contents (they hold player names), only row counts.

# db_query <sql> [psql -v args...]: one value per row, no headers. The SQL comes on
# stdin, so psql variables (:'iid') are interpolated and quoted by psql.
db_query() {
  local sql=$1
  shift
  printf '%s\n' "$sql" | docker exec -i "${DB_ASSERT_PG:-s2t-img-pg}" \
    psql -qtAX -v ON_ERROR_STOP=1 -U "${DB_ASSERT_USER:-labyrinth}" -d "${DB_ASSERT_DB:-labyrinth}" "$@"
}

# db_expect <what> <expected> <sql> [psql -v args...]: polls until the query prints
# exactly <expected>.
db_expect() {
  local what=$1 expected=$2 sql=$3 actual end
  shift 3
  end=$(($(date +%s) + ${DB_ASSERT_WAIT:-10}))
  while :; do
    actual=$(db_query "$sql" "$@" 2>&1) || true
    [ "$actual" = "$expected" ] && return 0
    [ "$(date +%s)" -lt "$end" ] || break
    sleep 0.3
  done
  printf 'expected %s = [%s], actual [%s]\n' "$what" "$expected" "$actual" >&2
  return 1
}

# _db_latest_game [bots]: SQL for the instance's latest game as
# "status snapshots=N results=N", plus " bots=N" when asked for.
_db_latest_game() {
  local bots=""
  [ "${1:-}" = bots ] && bots="|| ' bots=' || (SELECT count(*) FROM player_result r WHERE r.game_id = g.id AND r.is_bot)"
  printf '%s\n' "
SELECT g.status
       || ' snapshots=' || (SELECT count(*) FROM game_snapshot s WHERE s.game_id = g.id)
       || ' results='   || (SELECT count(*) FROM player_result r WHERE r.game_id = g.id)
       $bots
FROM game g
WHERE g.instance_id = :'iid'
ORDER BY g.started_at DESC
LIMIT 1;"
}

# assert_latest_game_running <instance-id>: status IN_GAME and a snapshot row.
assert_latest_game_running() {
  db_expect "latest game of $1" "IN_GAME snapshots=1 results=0" "$(_db_latest_game)" -v iid="$1"
}

# assert_latest_game_finished <instance-id> <players> [<bots>]: status FINISHED, no
# snapshot, one player_result row per player; with <bots>, that many rows are bots.
assert_latest_game_finished() {
  local iid=$1 players=$2 bots=${3:-}
  if [ -n "$bots" ]; then
    db_expect "latest game of $iid" "FINISHED snapshots=0 results=$players bots=$bots" \
      "$(_db_latest_game bots)" -v iid="$iid"
  else
    db_expect "latest game of $iid" "FINISHED snapshots=0 results=$players" \
      "$(_db_latest_game)" -v iid="$iid"
  fi
}

# assert_no_username_column: player_result exists and has no username column.
assert_no_username_column() {
  db_expect "player_result columns named username (of all its columns > 0)" "0 true" "
SELECT count(*) FILTER (WHERE column_name = 'username') || ' ' || (count(*) > 0)
FROM information_schema.columns
WHERE table_schema = 'public' AND table_name = 'player_result';"
}
