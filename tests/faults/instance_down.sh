#!/usr/bin/env bash
# O-01 / O-02: `docker stop game-2` while Traefik stays up. A TCP connect to
# Traefik's game2 port still succeeds (what a TCP-only probe would see), the
# WebSocket probe through Traefik fails, and GameInstanceDown for local-2 must
# reach the webhook sink (the local stand-in for the phone; the phone is a
# manual step) within 2 minutes. The autoscaler file keeps reporting local-2 as
# running, as between two autoscaler ticks; on a host where the autoscaler runs,
# its next tick reports the stop and starts the container again.
#
#   tests/faults/instance_down.sh [game-2]
# shellcheck source-path=SCRIPTDIR disable=SC2119 # faults_verdict/autoscaler take optional args
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

SVC=${1:-game-2}
case $SVC in game-1 | game-2) ;; *) echo "usage: $0 [game-1|game-2]" >&2; exit 2 ;; esac
N=${SVC#game-}
INST="local-$N" PORT=$((STACK_PORT_1 + N - 1))

tcp_ok() { python3 -c 'import socket,sys; socket.create_connection(("127.0.0.1", int(sys.argv[1])), 2).close()' "$1"; }

faults_begin O-01 "game instance down behind a running Traefik (O-01 automated, O-02)" \
  "TCP to Traefik:$PORT stays green; probe_success{instance=$INST} 0; GameInstanceDown at the webhook sink < 2 min after the stop"

t0=$(now)
docker stop "$(ct "$SVC")" >/dev/null
say "$SVC stopped after $(secs "$t0" "$(now)")s; Traefik $(health traefik)"
code=$(curl -s -o /dev/null -w '%{http_code}' "http://127.0.0.1:$PORT/game" || true)
say "Traefik answers HTTP $code on game port $PORT"
criterion "negative control: TCP connect to Traefik:$PORT succeeds (a TCP probe would stay green)" tcp_ok "$PORT"
tp=""
for _ in $(seq 1 30); do
  [ "$(prom_query "probe_success{instance=\"$INST\"}" | awk '{print $NF}')" = 0 ] && { tp=$(now); break; }
  sleep 2
done
criterion "WebSocket probe of $INST fails${tp:+ ($(secs "$t0" "$tp")s after the stop)}" [ -n "$tp" ]
if ts=$(wait_sink GameInstanceDown "$t0" 180 "instance=$INST"); then
  d=$(secs "$t0" "$ts")
  say "GameInstanceDown at the webhook sink ${d}s after the stop"
  criterion "GameInstanceDown at the webhook sink < 120 s (${d}s)" lt "$d" 120
else
  criterion "GameInstanceDown at the webhook sink" false
fi
criterion "TCP connect to Traefik:$PORT still succeeds at the end" tcp_ok "$PORT"
faults_verdict
