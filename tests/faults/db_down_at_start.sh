#!/usr/bin/env bash
# F-03: game-1 starts while Postgres is down. Flyway is off in the app (the
# schema comes from the migration job), so the server must start without the DB:
# healthy < 15 s, no restart loop, games playable; once Postgres is back, the
# next game is recorded without restarting game-1. Negative control: with
# SPRING_FLYWAY_ENABLED=true the app needs the DB at start and crash-loops.
#
# The measured start runs while k6 plays one game on game-2 (as in F-01: other
# games run on the VM). On an otherwise idle laptop the CPU governor keeps the
# clock low, and a container limited to 0.5 CPU then starts about twice as
# slowly (measured 12-14 s instead of 5-7 s); that start is measured first and
# printed for information only.
#
#   tests/faults/db_down_at_start.sh
# shellcheck source-path=SCRIPTDIR disable=SC2119 # faults_verdict/autoscaler take optional args
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

OBSERVE=${F03_OBSERVE:-60}

fault_cleanup() { k6_cleanup; }

# start_and_wait: docker restart game-1, prints "<seconds from its start to healthy or ->".
start_and_wait() {
  local started ht
  docker restart "$(ct game-1)" >/dev/null
  started=$(docker inspect -f '{{.State.StartedAt}}' "$(ct game-1)" | xargs -I{} date -d {} +%s.%3N)
  if ht=$(wait_health game-1 healthy 60); then secs "$started" "$ht"; else echo -; fi
}

faults_begin F-03 "database down at container start" \
  "healthy < 15 s after the start, restart count unchanged for ${OBSERVE}s, game playable; next game recorded once Postgres is back; negative control Flyway on: crash loop"

docker stop "$STACK_PG" >/dev/null
say "Postgres stopped"
h_idle=$(start_and_wait)
say "informational, idle host: game-1 healthy ${h_idle}s after its start (DB down)"
(cd "$REPO_ROOT" && k6 run --quiet -e TARGET=127.0.0.1 -e PORTS="$STACK_PORT_2" -e GAMES=1 -e DURATION=40s \
  loadtest/k6/game.js >"$FAULTS_TMP/k6.out" 2>&1) &
k6pid=$!
sleep 5
r0=$(restarts game-1)
started=$(date +%s)
h=$(start_and_wait)
wait "$k6pid" || say "k6 on game-2 exited non-zero (load only, not a criterion)"
if [ "$h" != - ]; then
  say "game-1 healthy ${h}s after its start (DB down, k6 game on game-2)"
  criterion "healthy < 15 s after the start with the DB down (${h}s)" lt "$h" 15
else
  criterion "healthy < 15 s after the start with the DB down (not healthy)" false
fi
sleep "$OBSERVE"
say "after ${OBSERVE}s: health $(health game-1), restarts $r0 -> $(restarts game-1)"
criterion "no restart loop (restart count unchanged, still healthy)" \
  [ "$(restarts game-1)/$(health game-1)" = "$r0/healthy" ]
criterion "game with the DB down: GAME_OVER" \
  python3 "$SMOKE" --url "$GAME1_URL" --game --name-prefix "smoke-$RUN_ID-f03" --timeout 120
docker logs --since "${started%.*}" "$(ct game-1)" 2>&1 | grep -E ' (WARN|ERROR) ' | sed -E 's/^\S+ +//' \
  | cut -c1-160 | sort | uniq -c | sort -rn | head -5 | sed 's/^/  game-1 log: /' || true

t_back=$(date +%s)
docker start "$STACK_PG" >/dev/null
wait_health postgres healthy 60 >/dev/null
say "Postgres back; game-1 not restarted (start time $(docker inspect -f '{{.State.StartedAt}}' "$(ct game-1)"))"
# Locally the app reaches Postgres by its service name; after failed lookups
# the JVM caches the negative DNS answer (10 s), and a game that starts in that
# window loses its record (the start insert fails, the finish then has no row).
# Production uses the DB VM's IP address. Wait that window out.
sleep 15
before=$(latest_game local-1 || true)
criterion "persistence resumes: next game GAME_OVER" \
  python3 "$SMOKE" --url "$GAME1_URL" --game --name-prefix "smoke-$RUN_ID-f03b" --timeout 120
if w=$(wait_recorded local-1 "${before% *}" 180); then
  say "next game recorded ${w}s after its GAME_OVER"
  criterion "persistence resumes: next game FINISHED with 2 result rows" true
else
  criterion "persistence resumes: next game FINISHED with 2 result rows" false
  docker logs --since "$t_back" "$(ct game-1)" 2>&1 | grep -E 'JdbcGameRecorder|Hikari|game-recorder' \
    | grep -vE '^\s+at ' | cut -c1-220 | tail -15 | sed 's/^/  recorder log: /' || true
fi

echo
say "negative control: SPRING_FLYWAY_ENABLED=true with the DB down"
docker stop "$STACK_PG" >/dev/null
ovr=$(override_file flyway "services:
  game-1:
    environment:
      SPRING_FLYWAY_ENABLED: \"true\"")
compose_with "$ovr" up -d --no-deps --force-recreate game-1 >/dev/null 2>&1
sleep "$OBSERVE"
nr=$(restarts game-1) nh=$(health game-1)
say "after ${OBSERVE}s: state $(state game-1), health $nh, restarts $nr"
docker logs "$(ct game-1)" 2>&1 | grep -m1 -E 'APPLICATION FAILED|Failed to|FlywayException|Connection to .* refused' | cut -c1-200 | sed 's/^/  log: /' || true
criterion "negative control detected: crash loop (restarts > 0 or not healthy)" \
  bash -c "[ '$nr' -gt 0 ] || [ '$nh' != healthy ]"
faults_verdict
