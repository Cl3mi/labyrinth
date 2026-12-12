#!/usr/bin/env bash
# G-01 (local): after a game with the players `Alice` and `Bob` through Traefik,
# Loki must have no line of the game containers that matches Alice|Bob|10.98.;
# the same search over the raw `docker logs` of game-1 must find the names
# (negative control: the names are logged, Alloy removes them before Loki).
# Only counts are printed, never the matching lines.
#
#   tests/faults/log_privacy.sh
# shellcheck source-path=SCRIPTDIR disable=SC2119 # faults_verdict/autoscaler take optional args
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

PATTERN='Alice|Bob|10\.98\.'

faults_begin G-01 "no player names or VPN addresses in Loki (local)" \
  "Loki lines of the game containers matching $PATTERN after a game of Alice and Bob: 0; docker logs: > 0"

t0=$(date +%s)
criterion "game of Alice and Bob through Traefik to GAME_OVER" \
  python3 "$SMOKE" --url "$GAME1_URL" --game --names Alice,Bob --timeout 120
# Alloy ships within seconds; wait until this game's (masked) lines are in Loki
q="{env=\"local\",container=~\"$STACK_PROJECT-game-[0-9]+-1\"}"
n=0
for _ in $(seq 1 30); do
  n=$(curl -fsG "$FULL_LOKI/loki/api/v1/query_range" --data-urlencode "query=$q" --data-urlencode limit=5000 \
    --data-urlencode "start=${t0}000000000" --data-urlencode "end=$(($(date +%s) + 60))000000000" \
    | python3 -c 'import json,sys; print(sum(len(s["values"]) for s in json.load(sys.stdin)["data"]["result"]))')
  [ "$n" -gt 0 ] && break
  sleep 2
done
sleep 5
hits=$(curl -fsG "$FULL_LOKI/loki/api/v1/query_range" --data-urlencode "query=$q |~ \`$PATTERN\`" \
  --data-urlencode limit=5000 --data-urlencode "start=$((t0 - 3600))000000000" \
  --data-urlencode "end=$(($(date +%s) + 60))000000000" \
  | python3 -c 'import json,sys; print(sum(len(s["values"]) for s in json.load(sys.stdin)["data"]["result"]))')
raw=$(docker logs --since "$t0" "$(ct game-1)" 2>&1 | grep -cE "$PATTERN" || true)
say "Loki: $n game line(s) since the game, $hits matching $PATTERN (last hour); docker logs of game-1: $raw matching"
criterion "Loki has this game's lines" [ "$n" -gt 0 ]
criterion "Loki: 0 lines matching $PATTERN" [ "$hits" -eq 0 ]
criterion "negative control: docker logs has the names ($raw lines)" [ "$raw" -gt 0 ]
faults_verdict
