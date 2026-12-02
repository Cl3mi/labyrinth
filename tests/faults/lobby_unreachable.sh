#!/usr/bin/env bash
# F-04 (down): the fake lobby is stopped during a game on game-1. The game must
# go on, the autoscaler (production values, --dry-run) must plan no start or stop
# on missing lobby data, and the lobby-exporter must report labyrinth_lobby_up 0.
#
# F-04b (hang): the fake lobby is restarted with --hang (accepts, never answers)
# during a game in which player 1 idles and player 2 has left. The lobby client
# shares the scheduler with the turn timer and the 30 s cleanup, so only the two
# sun.net timeouts in JAVA_TOOL_OPTIONS keep them running: the 120 s turn timer
# must pass player 1's turn (at most 5 s late), player 2's 30 s cleanup must run,
# and heartbeat errors must be logged. Negative control: game-1 without the two
# properties → the turn does not pass within 180 s.
#
#   tests/faults/lobby_unreachable.sh down|hang|all
# shellcheck source-path=SCRIPTDIR disable=SC2119 # faults_verdict/autoscaler take optional args
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

MODE=${1:-all}
CLIENTS="$REPO_ROOT/tests/faults/fault_clients.py"
fault_cleanup() { jobs -p | xargs -r kill 2>/dev/null || true; }

lobby_up_metric() { prom_query 'labyrinth_lobby_up' | awk 'NR == 1 {print $2}'; }

run_down() {
  faults_begin F-04 "lobby unreachable" \
    "game to GAME_OVER with the lobby down; autoscaler plans nothing; labyrinth_lobby_up 0; entries back after the restart"
  local out="$FAULTS_TMP/smoke.out" rc=0 pid t0 as t
  python3 "$SMOKE" --url "$GAME1_URL" --game --name-prefix "smoke-$RUN_ID-f04" --timeout 120 >"$out" 2>&1 &
  pid=$!
  wait_game local-1 IN_GAME 30 >/dev/null
  t0=$(now)
  docker stop "$(ct fake-lobby)" >/dev/null
  say "game running; fake lobby stopped"
  wait "$pid" || rc=$?
  grep -E '^(OK|FAIL)' "$out" | sed 's/^/  smoke: /'
  criterion "game with the lobby down reached GAME_OVER" [ "$rc" -eq 0 ]
  as=$(MIN_FREE=2 MIN_RUNNING=2 MAX_INSTANCES=10 autoscaler --dry-run 2>&1 || true)
  awk '{print "  autoscaler: " $0}' <<<"$as"
  criterion "autoscaler: lobby unreachable, no start/stop/restart planned" \
    bash -c "grep -q 'lobby unreachable' <<<'$as' && ! grep -qE '^(up -d|stop|restart) ' <<<'$as'"
  t=""
  for _ in $(seq 1 30); do
    [ "$(lobby_up_metric)" = 0 ] && { t=$(now); break; }
    sleep 2
  done
  criterion "labyrinth_lobby_up 0${t:+ after $(secs "$t0" "$t")s}" [ -n "$t" ]
  docker logs --since "${t0%.*}" "$(ct game-1)" 2>&1 | grep -E 'heartbeat|Management' | sed -E 's/^\S+ +//' \
    | cut -c1-150 | sort | uniq -c | sort -rn | head -3 | sed 's/^/  game-1 log: /' || true
  docker start "$(ct fake-lobby)" >/dev/null
  local n=0
  for _ in $(seq 1 30); do
    n=$(curl -fsS http://127.0.0.1:8080/servers 2>/dev/null | python3 -c 'import json,sys; print(len(json.load(sys.stdin)))' 2>/dev/null || echo 0)
    [ "$n" -ge 2 ] && break
    sleep 1
  done
  criterion "both servers listed again after the lobby is back ($n entries)" [ "$n" -ge 2 ]
  faults_verdict
}

# idle_case <label>: one idle-turn game with the lobby hanging; sets PASSED_AFTER
# (seconds or "") and leaves the client output in $FAULTS_TMP/idle-<label>.out.
idle_case() {
  local label=$1 ready="$FAULTS_TMP/ready-$1" go="$FAULTS_TMP/go-$1" out="$FAULTS_TMP/idle-$1.out" pid
  rm -f "$ready" "$go"
  python3 "$CLIENTS" idle-turn --url "$GAME1_URL" --ready-file "$ready" --go-file "$go" --wait 180 \
    --name-prefix "smoke-$RUN_ID-f04b$label" >"$out" 2>&1 &
  pid=$!
  wait_file "$ready" 30
  compose_with "$HANG" up -d --no-deps --force-recreate fake-lobby >/dev/null 2>&1
  T_HANG=$(now)
  say "$label: game running, fake lobby restarted with --hang"
  sleep 3
  touch "$go"
  wait "$pid" || true
  sed 's/^/  client: /' "$out"
  PASSED_AFTER=$(sed -n 's/^TURN_PASSED after=\([0-9.]*\)s.*/\1/p' "$out")
}

run_hang() {
  faults_begin F-04b "lobby hangs during a game" \
    "turn timer passes the idle turn <= 5 s late; 30 s AI conversion of the player who left; heartbeat errors logged; negative control without the sun.net timeouts: no turn pass within 180 s"
  HANG=$(override_file hang "services:
  fake-lobby:
    command: !override [python3, /lobby/fake_lobby.py, --host, 0.0.0.0, --port, \"8080\", --ttl, \"10\", --allow-inject, --hang]")
  idle_case main
  local closed conv late
  if [ -n "$PASSED_AFTER" ]; then
    late=$(awk -v a="$PASSED_AFTER" 'BEGIN { printf "%.1f", a - 120 }')
    criterion "turn timer passed the turn ${late}s after its 120 s" lt "$late" 5
  else
    criterion "turn timer passed the turn" false
  fi
  closed=$(sed -n 's/^CLOSED .* at=\([0-9.]*\)$/\1/p' "$FAULTS_TMP/idle-main.out")
  conv=$(docker logs --since "${T_HANG%.*}" -t "$(ct game-1)" 2>&1 | grep 'disconnected for 30s, permanently converting to AI' | awk 'NR == 1 {print $1}')
  if [ -n "$conv" ] && [ -n "$closed" ]; then
    conv=$(date -d "$conv" +%s.%3N)
    criterion "30 s AI conversion of player 2 ran $(secs "$closed" "$conv")s after its close" lt "$(secs "$closed" "$conv")" 40
  else
    criterion "30 s AI conversion of player 2 logged" false
  fi
  local hb
  hb=$(docker logs --since "${T_HANG%.*}" "$(ct game-1)" 2>&1 | grep -c 'Failed to send heartbeat' || true)
  docker logs --since "${T_HANG%.*}" "$(ct game-1)" 2>&1 | grep -m1 'Failed to send heartbeat' | cut -c1-200 | sed 's/^/  log: /' || true
  criterion "heartbeat errors logged ($hb)" [ "$hb" -gt 0 ]

  echo
  say "negative control: game-1 without the two sun.net timeout properties"
  stack_compose up -d --no-deps --force-recreate fake-lobby >/dev/null 2>&1
  local opts
  opts=$(docker inspect -f '{{range .Config.Env}}{{println .}}{{end}}' "$(ct game-1)" | sed -n 's/^JAVA_TOOL_OPTIONS=//p' \
    | sed -E 's/ ?-Dsun\.net\.client\.default(Connect|Read)Timeout=[0-9]+//g')
  local ovr
  ovr=$(override_file no-timeouts "services:
  game-1:
    environment:
      JAVA_TOOL_OPTIONS: \"$opts\"")
  echo "  JAVA_TOOL_OPTIONS: $opts"
  compose_with "$ovr" up -d --no-deps --force-recreate --wait game-1 >/dev/null 2>&1
  idle_case neg
  criterion "negative control detected: the turn did not pass within 180 s" [ -z "$PASSED_AFTER" ]
  faults_verdict
}

case $MODE in
  down) run_down ;;
  hang) run_hang ;;
  all) "$0" down && "$0" hang ;;
  *) echo "usage: $0 down|hang|all" >&2; exit 2 ;;
esac
