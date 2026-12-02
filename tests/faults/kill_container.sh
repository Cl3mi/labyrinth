#!/usr/bin/env bash
# F-01: a game container crashes mid-game; the restart policy brings it back, the
# server restores the game from its snapshot and both players reconnect with their
# tokens on the real client's schedule (protocol_smoke.py --reconnect). Runs
# F01_RUNS (3) times under load (k6 game.js GAMES=1 on game-2). Pass per run:
# routable through Traefik < 12 s after the crash, and both players reconnect
# with CONNECT_ACK within the client's 5 attempts (no manual dialog), the same
# game finishes. With the client's backoff (0.5, 1, 2, 4, 8 s) a container that
# is routable after 7.5 s gets its players back at attempt 4 or 5 (up to ~16 s).
# Negative control (asserted): restart: "no", the container stays down and the
# client gives up after its 5 attempts. Informational only (F01_HC_INFO=1):
# Docker's default healthcheck timing; Traefik's file provider routes without
# looking at container health, so health timing cannot break the reconnect.
#
# F-06 (--stale-snapshot): a game with idle players, `docker kill` (no automatic
# restart), then a start with LABYRINTH_RESTORE_MAX_SNAPSHOT_AGE=1s: the game must
# be aborted cleanly and the server healthy.
#
#   tests/faults/kill_container.sh [game-1]
#   tests/faults/kill_container.sh --stale-snapshot [game-1]
# shellcheck source-path=SCRIPTDIR disable=SC2119 # faults_verdict/autoscaler take optional args
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

MODE="kill"
if [ "${1:-}" = --stale-snapshot ]; then MODE=stale; shift; fi
SVC=${1:-game-1}
case $SVC in
  game-1) URL=$GAME1_URL IID=local-1 LOAD_PORT=$STACK_PORT_2 ;;
  game-2) URL=$GAME2_URL IID=local-2 LOAD_PORT=$STACK_PORT_1 ;;
  *) echo "usage: $0 [--stale-snapshot] [game-1|game-2]" >&2; exit 2 ;;
esac
RUNS=${F01_RUNS:-3}
K6_PID=""

fault_cleanup() {
  [ -z "$K6_PID" ] || kill "$K6_PID" 2>/dev/null || true
  k6_cleanup
}

# one_run <label>: game, crash, reconnect, same game finished. Sets ROUTABLE,
# HEALTHY, RECONNECT (seconds or "-"), ATTEMPT (highest reconnect attempt that
# succeeded, or "-") and RUN_OK (yes/no). ROUTABLE counts from the crash; the
# routability poll starts once the crash has taken effect (wait_routable).
one_run() {
  local label=$1 ready="$FAULTS_TMP/ready-$1" out="$FAULTS_TMP/smoke-$1.out" pid gid r0 t_kill t rc=0 rt ht
  ROUTABLE=- HEALTHY=- RECONNECT=- ATTEMPT=- RUN_OK=no
  rm -f "$ready"
  python3 "$SMOKE" --url "$URL" --game --reconnect --ready-file "$ready" \
    --name-prefix "smoke-$RUN_ID-f01$label" --timeout 150 >"$out" 2>&1 &
  pid=$!
  wait_file "$ready" 60 || { cat "$out"; kill "$pid" 2>/dev/null; return 0; }
  gid=$(wait_game "$IID" IN_GAME 10) || { kill "$pid" 2>/dev/null; return 0; }
  r0=$(restarts "$SVC")
  t_kill=$(now)
  crash "$SVC"
  say "run $label: crashed $SVC (game $gid, restarts before $r0)"
  if rt=$(wait_routable "$URL" 60 "$(ct "$SVC")" "$r0"); then ROUTABLE=$(secs "$t_kill" "$rt"); fi
  if ht=$(wait_health "$SVC" healthy 90); then HEALTHY=$(secs "$t_kill" "$ht"); fi
  wait "$pid" || rc=$?
  # the frame dump of a failure is long; RECONNECT/attempt/result lines suffice
  grep -E '^(RECONNECT|FAIL|OK)|^  .*attempt [0-9]' "$out" | sed 's/^/  smoke: /'
  t=$(sed -n 's/^RECONNECT .* reconnected=\([0-9.]*\) .*/\1/p' "$out" | sort -n | tail -1)
  [ -z "$t" ] || RECONNECT=$(secs "$t_kill" "$t")
  # both players back with CONNECT_ACK, none gave up (the client's dialog)
  if [ "$(grep -c '^RECONNECT .* result=CONNECT_ACK' "$out")" -eq 2 ] && ! grep -q 'result=GAVE_UP' "$out"; then
    ATTEMPT=$(sed -n 's/^RECONNECT .* attempt=\([0-9]*\) .*result=CONNECT_ACK.*/\1/p' "$out" | sort -n | tail -1)
  fi
  local st restarts_after
  st=$(DB_ASSERT_WAIT=10 db_status "$gid")
  restarts_after=$(restarts "$SVC")
  say "run $label: routable ${ROUTABLE}s, healthy ${HEALTHY}s, last player reconnected ${RECONNECT}s after the crash" \
    "(attempt ${ATTEMPT} of 5); smoke exit $rc; game $gid: $st; restarts $r0 -> $restarts_after"
  if [ "$rc" -eq 0 ] && [ "$ROUTABLE" != - ] && lt "$ROUTABLE" 12 && [ "$ATTEMPT" != - ] && [ "$ATTEMPT" -le 5 ] \
    && [[ $st == FINISHED* ]] && [ "$restarts_after" -eq $((r0 + 1)) ]; then
    RUN_OK=yes
  fi
  # the same game: the finished game is the one that was running at the crash
  [ "$(latest_game "$IID")" = "$gid FINISHED" ] || RUN_OK=no
}

start_load() {
  (cd "$REPO_ROOT" && k6 run --quiet --summary-export "$FAULTS_TMP/k6-$1.json" -e TARGET=127.0.0.1 \
    -e PORTS="$LOAD_PORT" -e GAMES=1 -e DURATION="$2" loadtest/k6/game.js >"$FAULTS_TMP/k6-$1.out" 2>&1) &
  K6_PID=$!
  sleep 3
}
stop_load() {
  [ -z "$K6_PID" ] || { wait "$K6_PID" || true; }
  K6_PID=""
  python3 -c 'import json,sys; m=json.load(open(sys.argv[1]))["metrics"]["move_response_ms"]; print("  load on the other game: move_response_ms p95 %.0f ms" % m["p(95)"])' \
    "$FAULTS_TMP/k6-$1.json" 2>/dev/null || { echo "  load: no k6 summary"; tail -3 "$FAULTS_TMP/k6-$1.out" | sed 's/^/  k6: /'; }
}

run_kill() {
  faults_begin F-01 "game container killed mid-game" \
    "per run: routable < 12 s after the crash, both players CONNECT_ACK within the client's 5 attempts (no dialog), same game FINISHED, restart count +1; median routable < 12 s; negative control restart \"no\": the client gives up"
  local i results=() routable=()
  for i in $(seq 1 "$RUNS"); do
    start_load "$i" 60
    one_run "$i"
    stop_load "$i"
    results+=("run $i: routable ${ROUTABLE}s healthy ${HEALTHY}s reconnected ${RECONNECT}s (attempt ${ATTEMPT}) ok=$RUN_OK")
    [ "$ROUTABLE" = - ] || routable+=("$ROUTABLE")
    criterion "run $i: routable < 12 s (${ROUTABLE}s), reconnect without dialog (attempt ${ATTEMPT} <= 5), same game finished" [ "$RUN_OK" = yes ]
    faults_baseline
  done
  local median=-
  [ ${#routable[@]} -eq 0 ] || median=$(printf '%s\n' "${routable[@]}" | sort -n | awk '{a[NR]=$1} END {print (NR%2 ? a[(NR+1)/2] : (a[NR/2]+a[NR/2+1])/2)}')
  printf '%s\n' "${results[@]}"
  echo "median routable: ${median}s (runs: ${routable[*]:-none})"
  criterion "median routable < 12 s at cpus 0.5" lt "${median/-/99}" 12

  echo
  say "negative control: restart \"no\" (the container stays down after the crash)"
  local ovr
  ovr=$(override_file no-restart "services:
  $SVC:
    restart: \"no\"")
  compose_with "$ovr" up -d --no-deps --force-recreate --wait "$SVC" >/dev/null 2>&1
  local ready="$FAULTS_TMP/ready-neg" out="$FAULTS_TMP/smoke-neg.out" pid rc=0 r0 t_kill nrt=""
  python3 "$SMOKE" --url "$URL" --game --reconnect --ready-file "$ready" \
    --name-prefix "smoke-$RUN_ID-f01n" --timeout 120 >"$out" 2>&1 &
  pid=$!
  wait_file "$ready" 60
  r0=$(restarts "$SVC")
  t_kill=$(now)
  crash "$SVC"
  if nrt=$(wait_routable "$URL" 30 "$(ct "$SVC")" "$r0" 2>/dev/null); then nrt=$(secs "$t_kill" "$nrt"); else nrt=""; fi
  wait "$pid" || rc=$?
  grep -E '^(RECONNECT|FAIL|OK)' "$out" | sed 's/^/  smoke: /'
  echo "  container state after the crash: $(state "$SVC"); routable within 30 s: ${nrt:-no}; smoke exit $rc"
  criterion "negative control detected: without a restart not routable within 30 s and the client gives up after 5 attempts (GAVE_UP)" \
    bash -c "[ -z '$nrt' ] && [ '$rc' -ne 0 ] && grep -q 'result=GAVE_UP' '$out'"
  faults_baseline

  # Informational, not a criterion: Docker's default healthcheck timing does not
  # gate routing (Traefik's file provider ignores container health).
  if [ "${F01_HC_INFO:-0}" = 1 ]; then
    say "informational: Docker's default healthcheck timing (interval 30s, timeout 30s, no start period)"
    ovr=$(override_file default-hc "services:
  $SVC:
    healthcheck:
      interval: 30s
      timeout: 30s
      start_period: 0s
      start_interval: 5s
      retries: 3")
    compose_with "$ovr" up -d --no-deps --force-recreate "$SVC" >/dev/null 2>&1
    wait_health "$SVC" healthy 120 >/dev/null || true
    one_run info-hc
    echo "informational (default healthcheck): routable ${ROUTABLE}s healthy ${HEALTHY}s reconnected ${RECONNECT}s ok=$RUN_OK"
    faults_baseline
  fi
  faults_verdict "cpus 0.5: $( lt "${median/-/99}" 12 && echo confirmed || echo 'not confirmed, back to 1.0')"
}

run_stale() {
  faults_begin F-06 "snapshot older than the maximum age" \
    "game ABORTED without snapshot, log 'too old to continue', game-1 healthy and LOBBY in the lobby, lobby smoke passes"
  python3 "$REPO_ROOT/loadtest/smoke/idle_client.py" --url "$URL" --game --seconds 60 \
    --name-prefix "smoke-$RUN_ID-f06" >"$FAULTS_TMP/idle.out" 2>&1 &
  local pid=$! gid st t0 ht
  gid=$(wait_game "$IID" IN_GAME 30)
  DB_ASSERT_PG=$STACK_PG DB_ASSERT_USER=postgres assert_latest_game_running "$IID"
  say "game $gid running with a snapshot: $(db_status "$gid")"
  docker kill "$(ct "$SVC")" >/dev/null
  kill "$pid" 2>/dev/null || true
  wait "$pid" 2>/dev/null || true
  sleep 2
  local ovr
  ovr=$(override_file stale "services:
  $SVC:
    environment:
      LABYRINTH_RESTORE_MAX_SNAPSHOT_AGE: 1s")
  t0=$(now)
  compose_with "$ovr" up -d --no-deps --force-recreate "$SVC" >/dev/null 2>&1
  ht=$(wait_health "$SVC" healthy 90) && say "healthy $(secs "$t0" "$ht")s after the start"
  st=$(db_status "$gid")
  say "game $gid after the start: $st"
  docker logs "$(ct "$SVC")" 2>&1 | grep -E 'too old to continue|Marking orphaned game' | sed 's/^/  log: /'
  criterion "game ABORTED, no snapshot row" [ "${st%% results=*}" = "ABORTED snapshots=0" ]
  criterion "log: snapshot too old" bash -c "docker logs '$(ct "$SVC")' 2>&1 | grep -q 'too old to continue'"
  criterion "$SVC healthy" [ "$(health "$SVC")" = healthy ]
  # the killed container's entry stays until the lobby's TTL (10 s) expires it
  local lobby="" i
  for i in $(seq 1 20); do
    lobby=$(curl -fsS http://127.0.0.1:8080/servers | python3 -c "import json,sys; print(' '.join(s['status'] for s in json.load(sys.stdin) if s['name'].endswith('#${SVC#game-}')))")
    [ "$lobby" = LOBBY ] && break
    sleep 1
  done
  say "lobby entry of $SVC after ${i}s: $lobby"
  criterion "lobby entry of $SVC is LOBBY (actual: $lobby)" [ "$lobby" = LOBBY ]
  criterion "lobby smoke passes" python3 "$SMOKE" --url "$URL" --name-prefix "smoke-$RUN_ID-f06s" --timeout 30
  faults_verdict
}

if [ "$MODE" = kill ]; then run_kill; else run_stale; fi
