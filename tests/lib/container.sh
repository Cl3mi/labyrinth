#!/usr/bin/env bash
# Runs the game image the way production does (hardening flags, limits, App
# values) next to its test companions on a private Docker network:
#   s2t-<p>-net, s2t-<p>-lobby (fake lobby), s2t-<p>-pg (throwaway Postgres),
#   s2t-<p>-game (the image under test).
# <p> is a short prefix per caller (img = level image, gate = gate scripts).
# Only the game port is published, on 127.0.0.1. Never points at the shared lobby.
# shellcheck source-path=SCRIPTDIR

CT_REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"

GAME_IMAGE=${GAME_IMAGE:-labyrinth-server:dev}
POSTGRES_IMAGE='postgres:17.12-alpine@sha256:f9cf3e1f0066f0eb0c48707d864f0ac5941e9ff454a072077d97a4d278d07d73'
PYTHON_IMAGE='python:3.13-slim@sha256:7249d5587b78209a006dc4a3b5340678f84ea729239193aa559962cd8c1fce50'

# Game container values (local profile of the App values).
GAME_PORT=${GAME_PORT:-19082}
GAME_INSTANCE_ID=local-1
GAME_SERVER_NAME='Team02 Local #1'
# 0.5 is provisional: ST-00 passed on an idle host; F-01 and P-00 under load confirm
# it, otherwise production and this default go back to 1.0.
GAME_CPUS=${GAME_CPUS:-0.5}
GAME_MEMORY=${GAME_MEMORY:-300m}
# JVM flags from the gates: Metaspace after a full game x 1.5 (M-00, with the CDS
# archive; without it Metaspace is ~46 MiB), C1 only (ST-00).
GAME_JAVA_OPTS=${GAME_JAVA_OPTS:--Xmx192m -XX:+UseSerialGC -XX:ReservedCodeCacheSize=32m -XX:MaxMetaspaceSize=16m -XX:TieredStopAtLevel=1 -XX:+ExitOnOutOfMemoryError -Dsun.net.client.defaultConnectTimeout=2000 -Dsun.net.client.defaultReadTimeout=3000}

PG_USER=labyrinth
PG_DB=labyrinth

# ct_up <p>: network, fake lobby and Postgres (removes leftovers of an earlier run first).
ct_up() {
  local p=$1
  ct_down "$p"
  docker network create "s2t-$p-net" >/dev/null
  ct_lobby_up "$p"
  ct_pg_up "$p"
}

ct_lobby_up() {
  local p=$1
  docker run -d --name "s2t-$p-lobby" --network "s2t-$p-net" \
    --read-only --cap-drop ALL --security-opt no-new-privileges \
    --user 65534:65534 -e PYTHONDONTWRITEBYTECODE=1 --memory 64m \
    -v "$CT_REPO_ROOT/tools/fake-lobby:/lobby:ro" \
    "$PYTHON_IMAGE" python3 /lobby/fake_lobby.py --host 0.0.0.0 --port 8080 --ttl 10 >/dev/null
}

# Throwaway Postgres in tmpfs, as its own uid, no published port.
ct_pg_up() {
  local p=$1
  CT_PG_PASSWORD=$(od -An -N16 -tx1 /dev/urandom | tr -d ' \n')
  # the password goes to docker by name (environment), never on its command line
  POSTGRES_PASSWORD=$CT_PG_PASSWORD docker run -d --name "s2t-$p-pg" --network "s2t-$p-net" \
    --read-only --cap-drop ALL --security-opt no-new-privileges --user 70:70 \
    --tmpfs /var/lib/postgresql/data:uid=70,gid=70,mode=0700 \
    --tmpfs /var/run/postgresql:uid=70,gid=70 --tmpfs /tmp:uid=70,gid=70 \
    --memory 256m \
    -e POSTGRES_USER="$PG_USER" -e POSTGRES_DB="$PG_DB" -e POSTGRES_PASSWORD \
    "$POSTGRES_IMAGE" -c max_connections=40 -c shared_buffers=32MB -c fsync=off >/dev/null
  for _ in $(seq 1 60); do
    # pg_isready alone also succeeds for the entrypoint's temporary init server
    if docker exec "s2t-$p-pg" pg_isready -q -h 127.0.0.1 -U "$PG_USER" -d "$PG_DB" 2>/dev/null \
       && docker exec "s2t-$p-pg" psql -qtA -h 127.0.0.1 -U "$PG_USER" -d "$PG_DB" -c 'select 1' >/dev/null 2>&1; then
      return 0
    fi
    sleep 0.5
  done
  echo "expected Postgres s2t-$p-pg ready within 30s, it is not" >&2
  return 1
}

# ct_game_run <p> [docker run args...] [-- command args...]: starts s2t-<p>-game
# detached; arguments after -- go after the image (e.g. with --entrypoint). Flyway
# is on (the app migrates the throwaway DB) unless SPRING_FLYWAY_ENABLED=false is
# exported. Flyway gets its own connection settings: on Postgres it needs more
# connections than the app's pool of 2 (production value) and would fail the
# start otherwise.
ct_game_run() {
  local p=$1 db_url="jdbc:postgresql://s2t-$1-pg:5432/$PG_DB" flyway=() opts=() cmd=()
  shift
  while [ $# -gt 0 ] && [ "$1" != -- ]; do opts+=("$1"); shift; done
  [ $# -eq 0 ] || { shift; cmd=("$@"); }
  if [ "${SPRING_FLYWAY_ENABLED:-true}" = true ]; then
    flyway=(-e SPRING_FLYWAY_URL="$db_url" -e SPRING_FLYWAY_USER="$PG_USER"
            -e SPRING_FLYWAY_PASSWORD)
  fi
  docker rm -f "s2t-$p-game" >/dev/null 2>&1 || true
  # passwords go to docker by name (environment), never on its command line
  SPRING_DATASOURCE_PASSWORD=$CT_PG_PASSWORD SPRING_FLYWAY_PASSWORD=$CT_PG_PASSWORD \
    docker run -d --name "s2t-$p-game" --network "s2t-$p-net" \
    --read-only --tmpfs /tmp --cap-drop ALL --security-opt no-new-privileges \
    --memory "$GAME_MEMORY" --memory-swap "$GAME_MEMORY" --cpus "$GAME_CPUS" --pids-limit 256 \
    -p "127.0.0.1:$GAME_PORT:$GAME_PORT" \
    -e SERVER_PORT="$GAME_PORT" -e SERVER_PUBLICHOST=localhost \
    -e SERVER_NAME="$GAME_SERVER_NAME" -e LABYRINTH_INSTANCE_ID="$GAME_INSTANCE_ID" \
    -e MANAGEMENT_API_URL="http://s2t-$p-lobby:8080" -e MANAGEMENT_SERVER_PORT=8081 \
    -e LOGGING_LEVEL_LABYRINTH_SERVER=INFO \
    -e SERVER_TOMCAT_MAX_CONNECTIONS=32 -e SERVER_TOMCAT_ACCEPT_COUNT=10 -e SERVER_TOMCAT_THREADS_MAX=20 \
    -e SPRING_DATASOURCE_URL="$db_url" \
    -e SPRING_DATASOURCE_USERNAME="$PG_USER" -e SPRING_DATASOURCE_PASSWORD \
    -e SPRING_DATASOURCE_HIKARI_MAXIMUM_POOL_SIZE=2 -e SPRING_DATASOURCE_HIKARI_CONNECTION_TIMEOUT=5000 \
    -e SPRING_FLYWAY_ENABLED="${SPRING_FLYWAY_ENABLED:-true}" "${flyway[@]}" \
    -e JAVA_TOOL_OPTIONS="$GAME_JAVA_OPTS" \
    "${opts[@]}" "$GAME_IMAGE" "${cmd[@]}" >/dev/null
}

# ct_wait_healthy <container> <timeout-s>: polls the Docker health status; prints
# the final status and returns 0 only for healthy.
ct_wait_healthy() {
  local c=$1 timeout=$2 status end
  end=$(($(date +%s) + timeout))
  while :; do
    status=$(docker inspect -f '{{if .State.Health}}{{.State.Health.Status}}{{else}}{{.State.Status}}{{end}}' "$c" 2>/dev/null)
    case $status in
      healthy) echo healthy; return 0 ;;
      unhealthy|exited|dead|"") echo "${status:-missing}"; return 1 ;;
    esac
    [ "$(date +%s)" -lt "$end" ] || { echo "$status"; return 1; }
    sleep 0.2
  done
}

# ct_http <container> <port> <path>: HTTP GET from inside the container (no curl in
# the image, management port never published); prints the body.
ct_http() {
  docker exec "$1" bash -c 'exec 3<>"/dev/tcp/127.0.0.1/$1" && printf "GET %s HTTP/1.0\r\n\r\n" "$2" >&3 && cat <&3' _ "$2" "$3" \
    | sed '1,/^\r$/d'
}

# ct_lobby_servers <p>: the fake lobby's GET /servers.
ct_lobby_servers() {
  docker exec "s2t-$1-lobby" python3 -c \
    'import sys, urllib.request; sys.stdout.write(urllib.request.urlopen("http://127.0.0.1:8080/servers", timeout=5).read().decode())'
}

# ct_smoke <args...>: protocol_smoke.py against the game port.
ct_smoke() {
  python3 "$CT_REPO_ROOT/loadtest/smoke/protocol_smoke.py" --url "ws://127.0.0.1:$GAME_PORT/game" "$@"
}

ct_down() {
  local p=$1
  docker rm -f "s2t-$p-game" "s2t-$p-lobby" "s2t-$p-pg" >/dev/null 2>&1 || true
  docker network rm "s2t-$p-net" >/dev/null 2>&1 || true
}
