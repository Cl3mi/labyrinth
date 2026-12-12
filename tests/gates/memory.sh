#!/usr/bin/env bash
# memory.sh [--idle S]
#
# Memory gate (M-00): peak memory of one game container idle in the lobby and
# during a 2-player game (protocol_smoke.py --game), with the planned JVM flags and
# the production limits. Prints, in MiB:
#   - VmRSS / VmHWM (peak RSS) of the JVM process (/proc/1/status);
#   - the container cgroup's memory.current / memory.peak (includes page cache);
#   - Metaspace, heap and code cache after the game (/actuator/prometheus);
#   - the suggested -XX:MaxMetaspaceSize (Metaspace x 1.5, rounded up to MiB);
#   - the check 10 x peak + 600 <= 3600, with peak = max(VmHWM, memory.peak).
#   GAME_IMAGE / GAME_JAVA_OPTS / GAME_MEMORY override the defaults in container.sh.
# shellcheck source-path=SCRIPTDIR
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
source "$HERE/../lib/container.sh"

idle=30
while [ $# -gt 0 ]; do
  case $1 in
    --idle) idle=${2:?}; shift ;;
    *) echo "usage: memory.sh [--idle S]" >&2; exit 2 ;;
  esac
  shift
done

P=gate
C="s2t-$P-game"
trap 'ct_down "$P"' EXIT

mib() { awk -v b="$1" 'BEGIN { printf "%.1f", b / 1048576 }'; }

# snapshot <label>: process and cgroup memory, in MiB.
snapshot() {
  local status rss hwm cur peak
  status=$(docker exec "$C" cat /proc/1/status)
  rss=$(awk '/^VmRSS:/ { print $2 * 1024 }' <<<"$status")
  hwm=$(awk '/^VmHWM:/ { print $2 * 1024 }' <<<"$status")
  cur=$(docker exec "$C" cat /sys/fs/cgroup/memory.current)
  peak=$(docker exec "$C" cat /sys/fs/cgroup/memory.peak)
  echo "$1: VmRSS $(mib "$rss") VmHWM $(mib "$hwm") cgroup.current $(mib "$cur") cgroup.peak $(mib "$peak") MiB"
  PEAK=$(awk -v a="$hwm" -v b="$peak" 'BEGIN { print (a > b ? a : b) }')
}

# metric <prometheus text> <series selector>: value of one series.
metric() { grep -F "$2" <<<"$1" | grep -v '^#' | awk '{ s += $NF } END { printf "%.0f", s }'; }

image_id=$(docker image inspect -f '{{.Id}}' "$GAME_IMAGE")
echo "image $GAME_IMAGE $image_id, git $(git -C "$HERE" rev-parse --short HEAD)"
echo "cpus $GAME_CPUS, memory $GAME_MEMORY (no swap), pids 256, idle ${idle}s, then one 2-player game"
echo "JAVA_TOOL_OPTIONS=$GAME_JAVA_OPTS"

ct_up "$P"
ct_game_run "$P"
ct_wait_healthy "$C" 180 >/dev/null || { echo "game container not healthy" >&2; docker logs --tail 50 "$C" >&2; exit 1; }
ct_smoke --name-prefix "smoke-m00" --timeout 30
sleep "$idle"
snapshot "idle (after start + lobby smoke + ${idle}s)"
idle_peak=$PEAK

ct_smoke --game --name-prefix "smoke-m00-game" --timeout 300
sleep 2
snapshot "after a 2-player game"
game_peak=$PEAK

prom=$(ct_http "$C" 8081 /actuator/prometheus)
meta=$(metric "$prom" 'jvm_memory_used_bytes{area="nonheap",id="Metaspace"')
heap=$(metric "$prom" 'jvm_memory_used_bytes{area="heap"')
heap_c=$(metric "$prom" 'jvm_memory_committed_bytes{area="heap"')
code=$(metric "$prom" 'jvm_memory_used_bytes{area="nonheap",id="CodeCache"')
[ "$code" != 0 ] || code=$(metric "$prom" 'jvm_memory_used_bytes{area="nonheap",id="CodeHeap')
echo "after the game: Metaspace $(mib "$meta") MiB, heap used $(mib "$heap") / committed $(mib "$heap_c") MiB, code cache $(mib "$code") MiB"
echo "suggested -XX:MaxMetaspaceSize=$(awk -v b="$meta" 'BEGIN { m = b * 1.5 / 1048576; r = int(m); if (r < m) r++; print r }')m"

oom=$(docker inspect -f '{{.State.OOMKilled}}' "$C")
peak=$(awk -v a="$idle_peak" -v b="$game_peak" 'BEGIN { print (a > b ? a : b) / 1048576 }')
total=$(awk -v p="$peak" 'BEGIN { printf "%.0f", 10 * p + 600 }')
echo "peak $(awk -v p="$peak" 'BEGIN { printf "%.1f", p }') MiB, OOMKilled $oom: 10 x peak + 600 = $total MiB (limit 3600)"
[ "$oom" = false ] && [ "$total" -le 3600 ]
