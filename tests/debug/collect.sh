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
# The game container's log holds test player names (smoke-<RUN_ID>-n) only.
for prefix in "${COLLECT_PREFIXES[@]}"; do
  docker ps -a --filter "name=^${prefix}" --format '{{.Names}}' 2>/dev/null | while IFS= read -r c; do
    docker inspect --format '{{json .State}}' "$c" >"$out/$c.state.json" 2>&1
    docker logs --tail 300 "$c" >"$out/$c.log" 2>&1
  done
done

# Fake lobbies (s2t-*-lobby, and s2t-*-fake-lobby-N of the compose stack): GET /servers.
docker ps --filter "name=^s2t-.*-lobby(-[0-9]+)?$" --format '{{.Names}}' 2>/dev/null | while IFS= read -r c; do
  docker exec "$c" python3 -c 'import sys, urllib.request; sys.stdout.write(urllib.request.urlopen("http://127.0.0.1:8080/servers", timeout=5).read().decode())' \
    >"$out/$c.servers.json" 2>&1
done

# Traefik of the local stack (API on 127.0.0.1:8088): routers, services, entry
# points (configuration and status only, no requests or addresses).
if docker ps --filter "name=^s2t-.*traefik" --format '{{.Names}}' 2>/dev/null | grep -q .; then
  for what in http/routers http/services http/middlewares entrypoints; do
    curl -fsS --max-time 5 "http://127.0.0.1:8088/api/$what" >"$out/traefik-${what//\//-}.json" 2>&1
  done
fi

# Prometheus of the local ops stack (127.0.0.1:19090): targets with their health
# and last error, firing and pending alerts, the rule groups' health.
if docker ps --filter "name=^s2t-.*prometheus" --format '{{.Names}}' 2>/dev/null | grep -q .; then
  curl -fsS --max-time 5 "http://127.0.0.1:19090/api/v1/targets" >"$out/prometheus-targets.json" 2>&1
  curl -fsS --max-time 5 "http://127.0.0.1:19090/api/v1/alerts" >"$out/prometheus-alerts.json" 2>&1
  curl -fsS --max-time 5 "http://127.0.0.1:19090/api/v1/rules" >"$out/prometheus-rules.json" 2>&1
fi

# Test Postgres (s2t-*-pg: the image level's, the stack's s2t-stack-pg and the
# DB tests' s2t-db?-pg): row counts and the last 5 games. game_snapshot holds
# player names and reconnect tokens, so it is only counted, never printed. The DB
# stack's containers have no "labyrinth" role; their superuser logs in over the
# local socket (peer), which docker exec provides.
docker ps --filter "name=^s2t-.*-pg$" --format '{{.Names}}' 2>/dev/null | while IFS= read -r c; do
  for user in postgres labyrinth; do
    docker exec -i "$c" psql -U "$user" -d labyrinth -X -v ON_ERROR_STOP=1 >"$out/$c.db.txt" 2>&1 <<'SQL' && break
SELECT 'game' AS table_name, status, count(*) FROM game GROUP BY status
UNION ALL SELECT 'player_result', NULL, count(*) FROM player_result
UNION ALL SELECT 'game_snapshot', NULL, count(*) FROM game_snapshot;
SELECT id, instance_id, server_name, status, started_at, ended_at, player_count
FROM game ORDER BY started_at DESC LIMIT 5;
SQL
  done
done

exit 0
