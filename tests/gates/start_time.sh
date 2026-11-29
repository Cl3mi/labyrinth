#!/usr/bin/env bash
# start_time.sh <cpus> [--runs N] [--c1] [--no-cds]
#
# Start-time gate (ST-00): seconds from `docker run` until the container is healthy
# and until protocol_smoke.py (lobby scenario) has passed against it, per run, plus
# the median of the smoke times.
#
# Conditions: production hardening and limits (300m, pids 256, the given CPUs),
# Postgres already migrated (Flyway off, like production), fake lobby. One warm-up
# start migrates the DB and fills the page cache; it is not counted.
#   GAME_IMAGE  image under test (default labyrinth-server:dev)
#   --c1        adds -XX:TieredStopAtLevel=1 (C1 compiler only)
#   --no-cds    starts with plain `java -jar /app/app.jar` (ignores the image's CDS archive)
# shellcheck source-path=SCRIPTDIR
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
source "$HERE/../lib/container.sh"

usage() { echo "usage: start_time.sh <cpus> [--runs N] [--c1] [--no-cds]" >&2; exit 2; }
[ $# -ge 1 ] || usage
GAME_CPUS=$1
shift
runs=3
run_args=()
while [ $# -gt 0 ]; do
  case $1 in
    --runs) runs=${2:?}; shift ;;
    --c1) GAME_JAVA_OPTS="$GAME_JAVA_OPTS -XX:TieredStopAtLevel=1" ;;
    --no-cds) run_args=(--entrypoint java -- -jar /app/app.jar) ;;
    *) usage ;;
  esac
  shift
done

now() { date +%s.%N; }
secs() { awk -v a="$1" -v b="$2" 'BEGIN { printf "%.2f", b - a }'; }

P=gate
trap 'ct_down "$P"' EXIT
ct_up "$P"

start_game() { ct_game_run "$P" "${run_args[@]}"; }

image_id=$(docker image inspect -f '{{.Id}}' "$GAME_IMAGE")
echo "image $GAME_IMAGE $image_id, git $(git -C "$HERE" rev-parse --short HEAD)"
echo "cpus $GAME_CPUS, memory $GAME_MEMORY (no swap), pids 256, runs $runs, cds $([ ${#run_args[@]} -eq 0 ] && echo image-default || echo off)"
echo "JAVA_TOOL_OPTIONS=$GAME_JAVA_OPTS"

# Warm-up: migrates the throwaway DB.
SPRING_FLYWAY_ENABLED=true start_game
ct_wait_healthy "s2t-$P-game" 180 >/dev/null || { echo "warm-up start not healthy" >&2; docker logs --tail 50 "s2t-$P-game" >&2; exit 1; }
docker rm -f "s2t-$P-game" >/dev/null

export SPRING_FLYWAY_ENABLED=false
results=()
failed=0
for i in $(seq 1 "$runs"); do
  t0=$(now)
  start_game
  if status=$(ct_wait_healthy "s2t-$P-game" 180); then
    t_healthy=$(now)
    if smoke=$(ct_smoke --name-prefix "smoke-st00-$i" --timeout 30 2>&1); then
      t_smoke=$(now)
      boot=$(docker logs "s2t-$P-game" 2>&1 | grep -oE 'Started Application in [0-9.]+ seconds' | grep -oE '[0-9.]+' || echo "?")
      results+=("$(secs "$t0" "$t_smoke")")
      echo "run $i: healthy $(secs "$t0" "$t_healthy")s, smoke ok $(secs "$t0" "$t_smoke")s (spring started in ${boot}s) | $smoke"
    else
      failed=$((failed + 1))
      echo "run $i: healthy $(secs "$t0" "$t_healthy")s, smoke FAILED: $smoke"
    fi
  else
    failed=$((failed + 1))
    echo "run $i: not healthy after $(secs "$t0" "$(now)")s (status $status)"
  fi
  docker rm -f "s2t-$P-game" >/dev/null
done

if [ ${#results[@]} -gt 0 ]; then
  median=$(printf '%s\n' "${results[@]}" | sort -n | awk '{ v[NR] = $1 } END { print (NR % 2) ? v[(NR + 1) / 2] : (v[NR / 2] + v[NR / 2 + 1]) / 2 }')
  echo "median smoke ok: ${median}s over ${#results[@]} run(s), $failed failed"
else
  echo "median smoke ok: n/a, $failed failed"
fi
[ "$failed" -eq 0 ]
