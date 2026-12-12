#!/usr/bin/env bash
# F-12: two players in the lobby of game-1 (no game started), `docker restart
# game-1`. A lobby is not persisted, so the players' tokens are unknown after the
# restart: the old token must get ACTION_ERROR PLAYER_NOT_FOUND, and CONNECT with
# the name (the real client's fallback) must put both back into LOBBY_STATE.
# protocol_smoke.py --reconnect does both on the real client's schedule.
#
#   tests/faults/lobby_restart.sh [game-1]
# shellcheck source-path=SCRIPTDIR disable=SC2119 # faults_verdict/autoscaler take optional args
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

SVC=${1:-game-1}
[ "$SVC" = game-1 ] || [ "$SVC" = game-2 ] || { echo "usage: $0 [game-1|game-2]" >&2; exit 2; }
URL="ws://127.0.0.1:$((STACK_PORT_1 + ${SVC#game-} - 1))/game"
fault_cleanup() { jobs -p | xargs -r kill 2>/dev/null || true; }

faults_begin F-12 "server restart during the lobby" \
  "old token -> ACTION_ERROR PLAYER_NOT_FOUND; CONNECT with the name -> both players in LOBBY_STATE"

ready="$FAULTS_TMP/ready" out="$FAULTS_TMP/smoke.out" rc=0
python3 "$SMOKE" --url "$URL" --reconnect --expect-reconnect player-not-found --ready-file "$ready" \
  --name-prefix "smoke-$RUN_ID-f12" --timeout 120 >"$out" 2>&1 &
pid=$!
wait_file "$ready" 30
t0=$(now)
docker restart "$(ct "$SVC")" >/dev/null
say "docker restart $SVC returned after $(secs "$t0" "$(now)")s"
ht=$(wait_health "$SVC" healthy 90) && say "healthy $(secs "$t0" "$ht")s after the restart command"
wait "$pid" || rc=$?
grep -E '^(RECONNECT|FAIL|OK)|^  .*attempt [0-9]' "$out" | sed 's/^/  smoke: /'
criterion "old token: ACTION_ERROR PLAYER_NOT_FOUND for both players" \
  [ "$(grep -c 'result=PLAYER_NOT_FOUND' "$out")" -eq 2 ]
criterion "CONNECT with the name: both back in LOBBY_STATE (smoke exit 0)" [ "$rc" -eq 0 ]
faults_verdict
