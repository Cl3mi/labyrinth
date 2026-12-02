#!/usr/bin/env bash
# M-01: ten game containers on one host: game-3 ... game-10 start next to game-1
# and game-2 (all at mem_limit 300m), k6 plays two games on game-1/2 for
# M01_SECONDS (60) while eight idle in their lobby. docker stats is sampled every
# 2 s; at the end each container's cgroup memory.peak is read. Pass as M-00:
# 10 x peak[MiB] + 600 <= 3600 with the highest per-container peak. Before each
# extra container the host must have M01_MIN_AVAIL_MIB (600) available, otherwise
# the run stops with the partial result (no OOM on the laptop).
#
#   tests/faults/ten_instances.sh
# shellcheck source-path=SCRIPTDIR disable=SC2119 # faults_verdict/autoscaler take optional args
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

SECS=${M01_SECONDS:-60}
MIN_AVAIL=${M01_MIN_AVAIL_MIB:-600}
SAMPLER=""
fault_cleanup() {
  [ -z "$SAMPLER" ] || kill "$SAMPLER" 2>/dev/null || true
  jobs -p | xargs -r kill 2>/dev/null || true
}
avail_mib() { awk '/MemAvailable/ {printf "%d", $2 / 1024}' /proc/meminfo; }

faults_begin M-01 "memory with 10 game containers" \
  "10 x peak[MiB] + 600 <= 3600 (peak = highest per-container peak of 10; 2 in a game via k6, 8 idle)"

started=(game-1 game-2) partial=""
for n in $(seq 3 10); do
  a=$(avail_mib)
  if [ "$a" -lt "$MIN_AVAIL" ]; then
    partial="stopped before game-$n: ${a} MiB available < ${MIN_AVAIL} MiB"
    say "$partial"
    break
  fi
  stack_compose up -d --no-deps "game-$n" >/dev/null 2>&1
  started+=("game-$n")
  say "game-$n started (host had ${a} MiB available)"
done
names=()
for s in "${started[@]}"; do names+=("$(ct "$s")"); done
for s in "${started[@]}"; do wait_health "$s" healthy 180 >/dev/null || say "$s not healthy"; done
say "${#started[@]} containers healthy; host $(avail_mib) MiB available"

samples="$FAULTS_TMP/stats.txt"
(while :; do docker stats --no-stream --format '{{.Name}} {{.MemUsage}}' "${names[@]}" >>"$samples" 2>/dev/null; sleep 2; done) &
SAMPLER=$!
krc=0
(cd "$REPO_ROOT" && k6 run --quiet --summary-export "$FAULTS_TMP/k6.json" -e TARGET=127.0.0.1 \
  -e PORTS="$STACK_PORT_1,$STACK_PORT_2" -e GAMES=2 -e DURATION="$SECS" loadtest/k6/game.js >"$FAULTS_TMP/k6.out" 2>&1) || krc=$?
kill "$SAMPLER" 2>/dev/null || true
SAMPLER=""
say "k6 GAMES=2 exit $krc; host $(avail_mib) MiB available at the end"

echo "  container            stats-max   memory.peak (MiB)"
worst=0
for c in "${names[@]}"; do
  smax=$(awk -v c="$c" '$1 == c { v = $2; u = v; gsub(/[0-9.]/, "", u); gsub(/[A-Za-z]/, "", v);
    m = (u == "GiB") ? v * 1024 : (u == "KiB") ? v / 1024 : v; if (m > x) x = m } END { printf "%.1f", x }' "$samples")
  peak=$(docker exec "$c" cat /sys/fs/cgroup/memory.peak 2>/dev/null | awk '{printf "%.1f", $1 / 1048576}' || echo 0)
  printf '  %-20s %9s   %9s\n' "${c#"$STACK_PROJECT"-}" "$smax" "$peak"
  for v in "$smax" "$peak"; do worst=$(awk -v a="$worst" -v b="$v" 'BEGIN { print (b > a ? b : a) }'); done
done
total=$(awk -v p="$worst" 'BEGIN { printf "%.0f", 10 * p + 600 }')
say "peak $worst MiB -> 10 x peak + 600 = $total MiB (limit 3600)"
criterion "k6 thresholds held with 10 containers (exit $krc)" [ "$krc" -eq 0 ]
criterion "10 x peak + 600 <= 3600 ($total)" [ "$total" -le 3600 ]
criterion "all 10 containers ran${partial:+ ($partial)}" [ -z "$partial" ]
faults_verdict "${partial:+PARTIAL: $partial}"
