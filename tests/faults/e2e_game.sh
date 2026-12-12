#!/usr/bin/env bash
# E2E-01 (automated part): the whole local stack is up (app with 2 game
# containers, db, agents, ops, fake lobby); the fake lobby lists `Team02 Local #1`
# with its URI, as the real client's server browser shows it; a 2-player game
# through Traefik reaches GAME_OVER; the DB has the game FINISHED with one
# player_result row per player, and player_result has no username column.
# The run with the real client is a manual step (deploy/local/README.md).
#
#   tests/faults/e2e_game.sh
# shellcheck source-path=SCRIPTDIR disable=SC2119 # faults_verdict/autoscaler take optional args
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

faults_begin E2E-01 "local game to GAME_OVER through the whole stack (automated part)" \
  "lobby lists Team02 Local #1 with ws://127.0.0.1:$STACK_PORT_1; game to GAME_OVER; game FINISHED with 2 player_result rows; no username column"

say "services: $(stack_compose ps --format '{{.Service}}={{.Health}}' | sort | xargs)"
lobby=$(curl -fsS http://127.0.0.1:8080/servers | python3 -c '
import json, sys
print(" ".join(sorted(s["name"].replace(" ", "_") + "|" + s["uri"] + "|" + s["status"] for s in json.load(sys.stdin))))')
say "fake lobby: $lobby"
criterion "lobby entry Team02 Local #1 -> ws://127.0.0.1:$STACK_PORT_1" \
  grep -q "Team02_Local_#1|ws://127.0.0.1:$STACK_PORT_1|LOBBY" <<<"$lobby"

out=$(python3 "$SMOKE" --url "$GAME1_URL" --game --name-prefix "smoke-$RUN_ID-e2e" --timeout 120 2>&1) && rc=0 || rc=$?
echo "$out"
criterion "game to GAME_OVER through Traefik (protocol_smoke --game exit 0)" [ "$rc" -eq 0 ]
criterion "game FINISHED, no snapshot, 2 player_result rows (1 AI)" \
  env DB_ASSERT_PG="$STACK_PG" DB_ASSERT_USER=postgres bash -c "source '$REPO_ROOT/tests/lib/db_assert.sh'; assert_latest_game_finished local-1 2 1"
criterion "player_result has no username column" \
  env DB_ASSERT_PG="$STACK_PG" DB_ASSERT_USER=postgres bash -c "source '$REPO_ROOT/tests/lib/db_assert.sh'; assert_no_username_column"
faults_verdict
