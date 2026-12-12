#!/usr/bin/env bash
# two_clients.sh: starts two game clients on this laptop for a test game against
# Stage 2 (both players on one machine, e.g. for the demo or S-03's real-client
# part). Checks first that the client JAR exists, that the Stage 2 IP answers over
# the VPN and which Team02 entries the lobby lists; then starts the two clients,
# each with its own log file. In each client: Multiplayer -> pick the same server
# (e.g. "Team02 Staging #1") -> enter a different name -> the first one to join
# starts the game.
#
#   cloud-project/stufe2/demo/two_clients.sh [--check]   --check: only the checks
#
# Build the JAR once (JDK 25 in a container, the host JDK may be newer):
#   bash -c 'source tests/lib/tools.sh; for m in Labyrinth.Contracts Labyrinth.ManagementClient; do (cd $m && mvn25 -q -B -DskipTests install); done; cd Labyrinth.Client && mvn25 -q -B -DskipTests package'
set -euo pipefail

REPO="$(cd "$(dirname "${BASH_SOURCE[0]}")/../../.." && pwd)"
JAR="$REPO/Labyrinth.Client/target/labyrinth-client-1.0.0.jar"
S2=$(python3 -c 'import json,sys; print(json.load(open(sys.argv[1]))["public_ip"])' "$REPO/deploy/envs/staging.json")
LOBBY=https://mgmt.dvl.spalx.dev/servers

[ -f "$JAR" ] || { echo "no client JAR at $JAR: build it first (header of this script)" >&2; exit 1; }
java -version 2>&1 | head -1
if timeout 5 bash -c "</dev/tcp/$S2/9182" 2>/dev/null; then echo "Stage 2 ($S2) answers on 9182"
else echo "Stage 2 ($S2) does not answer on 9182: is the VPN up? (sudo netbird up)" >&2; exit 1; fi
echo "Team02 entries in the lobby:"
curl -fsS -m 10 "$LOBBY" | python3 -c '
import json, sys
for s in json.load(sys.stdin):
    if str(s.get("name", "")).startswith("Team02"):
        name, uri, status, players = (str(s.get(k)) for k in ("name", "uri", "status", "currentPlayerCount"))
        print(f"  {name:<30} {uri:<28} {status} players={players}")'
[ "${1:-}" = --check ] && exit 0

logs=$(mktemp -d)
for n in 1 2; do
  java -jar "$JAR" >"$logs/client-$n.log" 2>&1 &
  echo "client $n started (pid $!, log $logs/client-$n.log)"
  sleep 2
done
echo "close both windows when done; the logs stay in $logs"
