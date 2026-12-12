#!/usr/bin/env bash
# F-07: the lobby is unauthenticated, so anyone can add entries with our names.
# While game-1 is in a game (two idle players), the fake lobby gets an idle
# duplicate of `Team02 Local #1` (same name and URI, LOBBY, 0 players) and an
# entry with that name and a foreign URI. The autoscaler runs every 30 s for
# F07_SECONDS (600) with IDLE_BEFORE_STOP=300 and MIN_FREE=0 MIN_RUNNING=1
# MAX_INSTANCES=2 (with the production minimums nothing could be stopped on a
# 2-container stack); game-2 holds one open connection, so only game-1's fate
# depends on the data. game-1 must never be stopped, LobbySpoofing must fire.
# Negative control (IDLE_BEFORE_STOP=60): the open-connections check disabled
# (a metrics page without connections), N1 with the same lobby, N2 with a lobby
# that reports game-1 idle (an attacker can overwrite the real entry too).
# rollout.py --dry-run is checked with the rollout script itself.
#
#   tests/faults/lobby_spoof.sh       (F07_SECONDS=600 F07_NEG_SECONDS=120)
# shellcheck source-path=SCRIPTDIR disable=SC2119 # faults_verdict/autoscaler take optional args
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

SECS=${F07_SECONDS:-600}
NEG_SECS=${F07_NEG_SECONDS:-120}
STUB_PORT=18099
STUB_PID=""

fault_cleanup() {
  [ -z "$STUB_PID" ] || kill "$STUB_PID" 2>/dev/null || true
  jobs -p | xargs -r kill 2>/dev/null || true
  # the injected entries live only in the fake lobby's memory
  docker restart "$(ct fake-lobby)" >/dev/null 2>&1 || true
}

# ticks <seconds> <log label>: the autoscaler every 30 s; echoes its output and
# returns the first tick time (epoch) that planned "stop game-1" in STOPPED_AT.
ticks() {
  local end=$((SECONDS + $1)) out next
  STOPPED_AT=""
  while [ "$SECONDS" -lt "$end" ]; do
    next=$((SECONDS + 30))
    out=$(autoscaler 2>&1 || true)
    printf '  [%s] %s tick: %s\n' "$(date -u +%H:%M:%S)" "$2" "$(tr '\n' ';' <<<"${out:-no action}")"
    if grep -q '^stop game-1' <<<"$out" && [ -z "$STOPPED_AT" ]; then STOPPED_AT=$(now); fi
    [ -z "$STOPPED_AT" ] || break
    sleep $((next - SECONDS > 0 ? next - SECONDS : 0))
  done
}

faults_begin F-07 "spoofed lobby entries for an instance in a game" \
  "no autoscaler tick stops game-1 in ${SECS}s, its start time unchanged; LobbySpoofing at the webhook sink; negative control open-connections check off: game-1 stopped"

python3 "$REPO_ROOT/loadtest/smoke/idle_client.py" --url "$GAME1_URL" --game --seconds $((SECS + NEG_SECS + 120)) \
  --name-prefix "smoke-$RUN_ID-f07" >"$FAULTS_TMP/idle.out" 2>&1 &
python3 "$REPO_ROOT/loadtest/smoke/conn_probe.py" "$GAME2_URL=1" --hold $((SECS + NEG_SECS + 120)) >/dev/null 2>&1 &
wait_game local-1 IN_GAME 30 >/dev/null
started=$(docker inspect -f '{{.State.StartedAt}}' "$(ct game-1)")
t_inject=$(now)
curl -fsS -H 'Content-Type: application/json' http://127.0.0.1:8080/_inject -d "[
  {\"id\": \"spoof-dup\", \"name\": \"Team02 Local #1\", \"uri\": \"ws://127.0.0.1:$STACK_PORT_1\", \"status\": \"LOBBY\",
   \"currentPlayerCount\": 0, \"maxPlayers\": 4, \"lastSeen\": \"$(utc)\"},
  {\"id\": \"spoof-foreign\", \"name\": \"Team02 Local #1\", \"uri\": \"ws://203.0.113.7:$STACK_PORT_1\", \"status\": \"LOBBY\",
   \"currentPlayerCount\": 0, \"maxPlayers\": 4, \"lastSeen\": \"$(utc)\"}]" >/dev/null
lobby=$(curl -fsS http://127.0.0.1:8080/servers | python3 -c 'import json, sys
print("; ".join(" ".join(str(e[k]) for k in ("name", "uri", "status", "currentPlayerCount")) for e in json.load(sys.stdin)))')
say "lobby now: $lobby"

export MIN_FREE=0 MIN_RUNNING=1 MAX_INSTANCES=2 IDLE_BEFORE_STOP=300
rm -rf "$STACK_ENV_DIR/autoscaler-state"
ticks "$SECS" main
criterion "no tick planned stop game-1 in ${SECS}s" [ -z "$STOPPED_AT" ]
criterion "game-1 running with the same start time" \
  [ "$(state game-1) $(docker inspect -f '{{.State.StartedAt}}' "$(ct game-1)")" = "running $started" ]
if ts=$(wait_sink LobbySpoofing "$t_inject" 60); then
  say "LobbySpoofing at the webhook sink $(secs "$t_inject" "$ts")s after the injection"
  criterion "LobbySpoofing reached the webhook sink" true
else
  say "LobbySpoofing state: $(alert_state LobbySpoofing)"
  criterion "LobbySpoofing reached the webhook sink" false
fi

echo
say "negative control: open-connections check disabled (metrics page without connections), IDLE_BEFORE_STOP=60"
stub="$FAULTS_TMP/stub"
mkdir -p "$stub"
printf '# TYPE traefik_open_connections gauge\n' >"$stub/metrics"
curl -fsS http://127.0.0.1:8080/servers | python3 -c '
import json, sys
s = json.load(sys.stdin)
for e in s:
    if e["name"] == "Team02 Local #1":
        e["status"], e["currentPlayerCount"] = "LOBBY", 0
json.dump(s, sys.stdout)' >"$stub/servers"
python3 -m http.server "$STUB_PORT" --bind 127.0.0.1 --directory "$stub" >/dev/null 2>&1 &
STUB_PID=$!
sleep 1
# MIN_RUNNING=0: N1 may stop game-2 (its open connection no longer counts), and
# game-1 must still be stoppable after that
export IDLE_BEFORE_STOP=60 MIN_RUNNING=0 METRICS_URL="http://127.0.0.1:$STUB_PORT/metrics"
rm -rf "$STACK_ENV_DIR/autoscaler-state"
ticks "$NEG_SECS" N1
say "N1 (same spoofed lobby, real entry IN_GAME): $([ -n "$STOPPED_AT" ] && echo 'game-1 stopped' || echo 'not stopped: the busiest matching entry is still the real IN_GAME one')"
if [ -z "$STOPPED_AT" ]; then
  export LOBBY_URL="http://127.0.0.1:$STUB_PORT/servers"
  rm -rf "$STACK_ENV_DIR/autoscaler-state"
  ticks "$NEG_SECS" N2
fi
sleep 2
when=never
[ -z "$STOPPED_AT" ] || when="$(secs "$t_inject" "$STOPPED_AT")s after the injection"
say "negative control: stop of game-1 planned: $when; game-1 $(state game-1)"
criterion "negative control detected: without the open-connections check game-1 is stopped" \
  [ "${STOPPED_AT:+planned} $(state game-1)" = "planned exited" ]
faults_verdict
