#!/usr/bin/env bash
# F-02: Postgres stops while a game runs on game-1. The game must go on to
# GAME_OVER (the server writes records asynchronously), an alert about the
# database must reach the webhook sink, and once Postgres is back the next game
# must be recorded. postgres-exporter keeps answering while Postgres is down
# (up 1, pg_up 0), so the alert is PostgresDown; the script also records that
# TargetDown stays silent.
#
#   tests/faults/db_down_midgame.sh
# shellcheck source-path=SCRIPTDIR disable=SC2119 # faults_verdict/autoscaler take optional args
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

fault_cleanup() { jobs -p | xargs -r kill 2>/dev/null || true; }

faults_begin F-02 "database down mid-game" \
  "game to GAME_OVER with the DB down; PostgresDown at the webhook sink; next game FINISHED with 2 result rows after the restart"

out="$FAULTS_TMP/smoke.out" rc=0
python3 "$SMOKE" --url "$GAME1_URL" --game --name-prefix "smoke-$RUN_ID-f02" --timeout 180 >"$out" 2>&1 &
pid=$!
gid=$(wait_game local-1 IN_GAME 30)
t_stop=$(now)
docker stop "$STACK_PG" >/dev/null
say "game $gid IN_GAME; Postgres stopped after $(secs "$t_stop" "$(now)")s"
wait "$pid" || rc=$?
grep -E '^(OK|FAIL)' "$out" | sed 's/^/  smoke: /'
criterion "the game with the DB down reached GAME_OVER (smoke exit 0)" [ "$rc" -eq 0 ]
docker logs --since "${t_stop%.*}" "$(ct game-1)" 2>&1 | grep -E ' (WARN|ERROR) ' | sed -E 's/^\S+ +//' \
  | cut -c1-160 | sort | uniq -c | sort -rn | head -5 | sed 's/^/  game-1 log: /' || true

# 420 s: a repeat of the same alert group waits for its group_interval (5 m)
if ta=$(wait_sink PostgresDown "$t_stop" 420); then
  say "PostgresDown at the webhook sink $(secs "$t_stop" "$ta")s after the stop"
  criterion "PostgresDown reached the webhook sink" true
else
  criterion "PostgresDown reached the webhook sink" false
fi
say "TargetDown (postgres job): $(alert_state TargetDown 'instance=postgres-exporter'); pg_up / up: $(prom_query 'pg_up' | awk '{print $2}') / $(prom_query 'up{job="postgres"}' | awk '{print $2}')"

t_start=$(now)
t_back=${t_start%.*}
docker start "$STACK_PG" >/dev/null
wait_health postgres healthy 60 >/dev/null
say "Postgres healthy $(secs "$t_start" "$(now)")s after the start"
# Locally the app reaches Postgres by its service name; after failed lookups
# the JVM caches the negative DNS answer (10 s), and a game that starts in that
# window loses its record (the start insert fails, the finish then has no row).
# Production uses the DB VM's IP address. Wait that window out.
sleep 15
say "game played during the outage: $(db_status "$gid")"
criterion "next game after the restart: GAME_OVER" \
  python3 "$SMOKE" --url "$GAME1_URL" --game --name-prefix "smoke-$RUN_ID-f02b" --timeout 120
if w=$(wait_recorded local-1 "$gid" 180); then
  say "next game recorded ${w}s after its GAME_OVER"
  criterion "next game recorded: FINISHED, no snapshot, 2 result rows" true
else
  criterion "next game recorded: FINISHED, no snapshot, 2 result rows" false
  docker logs --since "$t_back" "$(ct game-1)" 2>&1 | grep -E 'JdbcGameRecorder|Hikari|game-recorder' \
    | grep -vE '^\s+at ' | cut -c1-220 | tail -15 | sed 's/^/  recorder log: /' || true
fi
say "game played during the outage, at the end: $(db_status "$gid")"
faults_verdict
