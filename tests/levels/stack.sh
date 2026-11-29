#!/usr/bin/env bash
# Level stack: the app stack as production runs it (deploy/app/compose.yml) with
# the local override (deploy/local/compose.override.yml): Traefik, game-1 and
# game-2 (image from level image), fake lobby. Compose project s2t-stack.
# Checks: compose config for every environment, smoke and a full game through
# Traefik on game1 and game2, fake lobby entries, per-IP connection limit, the
# connection metric the autoscaler reads, and an access log without client
# addresses. Every local client reaches Traefik from the bridge gateway, so the
# checks run one after another and close their connections.
# The stack stays up until check.sh has run the collector, then TEARDOWN removes it.

STACK_PROJECT=s2t-stack
STACK_ENV_DIR=""
STACK_PORT_1=9082
STACK_PORT_2=9083
STACK_LIMIT=5

stack_compose() {
  docker compose -p "$STACK_PROJECT" --env-file "$STACK_ENV_DIR/local.app.env" \
    -f "$REPO_ROOT/deploy/app/compose.yml" -f "$REPO_ROOT/deploy/local/compose.override.yml" "$@"
}

# Renders the local app env (outside tests/out, so the collector never sees it).
# The digest is the local image's ID; the override runs the local image by tag.
stack_render() {
  local digest
  digest=$(docker image inspect -f '{{.Id}}' "${GAME_IMAGE:-labyrinth-server:dev}")
  DB_APP_PASSWORD=$(od -An -N16 -tx1 /dev/urandom | tr -d ' \n') \
    python3 "$REPO_ROOT/deploy/scripts/render_env.py" local app --digest "$digest" >"$STACK_ENV_DIR/local.app.env"
}

stack_config() {
  local e d="sha256:0000000000000000000000000000000000000000000000000000000000000000"
  for e in local staging prod; do
    DB_APP_PASSWORD=x python3 "$REPO_ROOT/deploy/scripts/render_env.py" "$e" app --digest "$d" >"$STACK_ENV_DIR/$e.cfg.env"
    docker compose -p "s2t-cfg-$e" --env-file "$STACK_ENV_DIR/$e.cfg.env" -f "$REPO_ROOT/deploy/app/compose.yml" config -q
    echo "config $e ok"
  done
  python3 "$REPO_ROOT/tests/security/compose_audit.py" "$REPO_ROOT/deploy/app/compose.yml"
  python3 "$REPO_ROOT/tests/security/compose_audit.py" "$REPO_ROOT/deploy/app/compose.yml" \
    "$REPO_ROOT/deploy/local/compose.override.yml"
}

stack_up() {
  stack_render
  stack_compose down -v --remove-orphans >/dev/null 2>&1 || true
  stack_compose up -d --wait --wait-timeout 120 traefik fake-lobby game-1 game-2
  stack_compose ps --format '{{.Service}} {{.State}} {{.Health}}'
  # only the four local services run (no game-3..10)
  expect_eq "running services" "fake-lobby game-1 game-2 traefik" \
    "$(stack_compose ps --format '{{.Service}}' | sort | xargs)"
  expect_eq "Traefik routers" "game-1@file game-2@file" \
    "$(curl -fsS http://127.0.0.1:8088/api/http/routers | python3 -c 'import json,sys; print(" ".join(sorted(r["name"] for r in json.load(sys.stdin) if r["name"].startswith("game-"))))')"
}

stack_smoke() {
  local port
  for port in "$STACK_PORT_1" "$STACK_PORT_2"; do
    python3 "$REPO_ROOT/loadtest/smoke/protocol_smoke.py" --url "ws://127.0.0.1:$port/game" \
      --name-prefix "smoke-$RUN_ID-s$port" --timeout 30
  done
}

stack_game() {
  local port
  for port in "$STACK_PORT_1" "$STACK_PORT_2"; do
    python3 "$REPO_ROOT/loadtest/smoke/protocol_smoke.py" --url "ws://127.0.0.1:$port/game" --game \
      --name-prefix "smoke-$RUN_ID-g$port" --timeout 120
  done
}

stack_lobby() {
  local want="Team02 Local #1|ws://127.0.0.1:$STACK_PORT_1|LOBBY Team02 Local #2|ws://127.0.0.1:$STACK_PORT_2|LOBBY"
  local got="" end=$((SECONDS + 15))
  while [ "$SECONDS" -lt "$end" ]; do
    got=$(curl -fsS http://127.0.0.1:8080/servers | python3 -c \
      'import json,sys; print(" ".join(sorted(s["name"]+"|"+s["uri"]+"|"+s["status"] for s in json.load(sys.stdin))))')
    [ "$got" = "$want" ] && break
    sleep 1
  done
  expect_eq "fake lobby entries" "$want" "$got"
}

# limit + 1 connections from one address on game1: the extra one is refused.
stack_limit() {
  local out
  out=$(python3 "$REPO_ROOT/loadtest/smoke/conn_probe.py" "ws://127.0.0.1:$STACK_PORT_1/game=$((STACK_LIMIT + 1))")
  echo "$out"
  expect_eq "connections on game1" "accepted=$STACK_LIMIT refused=1" "$(tail -1 <<<"$out" | cut -d' ' -f2-)"
  grep -q "#$((STACK_LIMIT + 1)) .*429" <<<"$out" \
    || { echo "expected the refused handshake to be HTTP 429, got: $(grep "#$((STACK_LIMIT + 1)) " <<<"$out")" >&2; return 1; }
}

# The autoscaler reads traefik_open_connections{entrypoint="gameN"}; an open
# connection on game2 must show up there.
stack_metric() {
  python3 "$REPO_ROOT/loadtest/smoke/conn_probe.py" "ws://127.0.0.1:$STACK_PORT_2/game=1" --hold 3 >/dev/null &
  local pid=$! value
  sleep 1.5
  value=$(curl -fsS http://127.0.0.1:8899/metrics | sed -n 's/^traefik_open_connections{entrypoint="game2",protocol="TCP"} //p')
  wait "$pid"
  expect_eq 'traefik_open_connections{entrypoint="game2",protocol="TCP"} with one connection' 1 "$value"
}

# Access log: JSON, with the requests of this run, but no client address or headers.
stack_access_log() {
  local log
  log=$(docker logs "$STACK_PROJECT-traefik-1" 2>/dev/null | grep '"RouterName"')
  expect_eq "access log lines for router game-1 present" yes \
    "$(grep -q '"RouterName":"game-1@file"' <<<"$log" && echo yes || echo no)"
  expect_eq "client address or headers in the access log" none \
    "$(grep -oE '"(ClientHost|ClientAddr|ClientPort|request_[A-Za-z-]+|origin_[A-Za-z-]+|downstream_[A-Za-z-]+)"' <<<"$log" | sort -u | xargs || true)none"
}

# Removes the env dir (it holds the throwaway DB password) first, then the
# project by its label, which also works when the env file was never written.
stack_teardown() {
  [ -z "$STACK_ENV_DIR" ] || rm -rf "$STACK_ENV_DIR"
  (cd / && docker compose -p "$STACK_PROJECT" down -v --remove-orphans)
}

level_stack() {
  STACK_ENV_DIR=$(mktemp -d)
  TEARDOWN+=(stack_teardown)
  check stack-compose-config stack_config
  check stack-up-healthy stack_up
  check stack-smoke-traefik stack_smoke
  check stack-game-traefik stack_game
  check stack-lobby-entries stack_lobby
  check stack-per-ip-limit stack_limit
  check stack-open-connections-metric stack_metric
  check stack-access-log-no-client stack_access_log
}
