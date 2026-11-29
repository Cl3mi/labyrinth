#!/usr/bin/env bash
# collect.sh <dir>: gather what exists for debugging a failed run into <dir>/collect,
# skipping what is missing. Never writes env files or container Config.Env.
set -uo pipefail

# Extension point: name prefixes of the containers that belong to the system under
# test. Only these are collected, never the laptop's unrelated containers. Later
# tasks add their compose project prefixes here.
COLLECT_PREFIXES=(s2t-)

dir=${1:?usage: collect.sh <dir>}
out="$dir/collect"
mkdir -p "$out"

if ! command -v docker >/dev/null 2>&1; then
  echo "docker not available" >"$out/docker.txt"
  exit 0
fi

docker ps -a >"$out/docker-ps.txt" 2>&1

# Per container (COLLECT_PREFIXES only): state with health log, last 300 log lines.
for prefix in "${COLLECT_PREFIXES[@]}"; do
  docker ps -a --filter "name=^${prefix}" --format '{{.Names}}' 2>/dev/null | while IFS= read -r c; do
    docker inspect --format '{{json .State}}' "$c" >"$out/$c.state.json" 2>&1
    docker logs --tail 300 "$c" >"$out/$c.log" 2>&1
  done
done

exit 0
