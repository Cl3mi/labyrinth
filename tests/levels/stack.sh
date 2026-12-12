#!/usr/bin/env bash
# Level stack: the app stack as production runs it (deploy/app/compose.yml) with
# the DB stack as on staging (deploy/db/compose.yml + compose.staging.yml) and the
# local override (deploy/local/compose.override.yml): Postgres, Traefik, game-1 and
# game-2 (image from level image, as labyrinth_app with Flyway off), fake lobby.
# Compose project s2t-stack. The migration job (deploy/db/migrate.sh) runs between
# Postgres and the game containers, as in a deploy.
# Checks: compose config and audit for every environment, migration job, smoke and
# a full game through Traefik on game1 and game2 (recorded in the DB), fake lobby
# entries, per-IP connection limit, the connection metric the autoscaler reads, an
# access log without client addresses; then the DB tests, each on its own
# throwaway DB stack: roles (tests/db/test_roles.sh), nightly cleanup R-07
# (tests/db/test_maintenance.sh), backup/restore round trip with dump scope and
# Object Lock R-02/R-08/S-18 (tests/backup/test_backup.sh). Every local client
# reaches Traefik from the bridge gateway, so the checks run one after another and
# close their connections.
# Agents: compose audit + node-exporter, Alloy redaction and rate limit (deploy/agents).
# The stack stays up until check.sh has run the collector, then TEARDOWN removes it.
# shellcheck source-path=SCRIPTDIR source=../lib/db_assert.sh source=../lib/dbstack.sh
source "$REPO_ROOT/tests/lib/db_assert.sh"
source "$REPO_ROOT/tests/lib/dbstack.sh"

STACK_PROJECT=s2t-stack
STACK_ENV_DIR=""
STACK_PORT_1=9082
STACK_PORT_2=9083
STACK_LIMIT=5
# Postgres of the stack (container_name in deploy/db/compose.yml); the name
# matches tests/debug/collect.sh's s2t-*-pg.
STACK_PG=s2t-stack-pg
APP_COMPOSE="$REPO_ROOT/deploy/app/compose.yml"
DB_COMPOSE="$REPO_ROOT/deploy/db/compose.yml"
DB_STAGING_COMPOSE="$REPO_ROOT/deploy/db/compose.staging.yml"
AGENTS_COMPOSE="$REPO_ROOT/deploy/agents/compose.yml"
OPS_COMPOSE="$REPO_ROOT/deploy/ops/compose.yml"
LOCAL_OVERRIDE="$REPO_ROOT/deploy/local/compose.override.yml"
# Locally app, db, agents and ops are one Compose project (the override adapts all
# of them); this level starts only the app and db services, level full the rest.
# STACK_EXTRA_FILES: more -f files (level full adds its generated override).
STACK_EXTRA_FILES=()

stack_compose() {
  local extra=() f
  for f in "${STACK_EXTRA_FILES[@]}"; do extra+=(-f "$f"); done
  DB_CONTAINER=$STACK_PG docker compose -p "$STACK_PROJECT" --env-file "$STACK_ENV_DIR/local.env" \
    -f "$APP_COMPOSE" -f "$DB_COMPOSE" -f "$DB_STAGING_COMPOSE" -f "$AGENTS_COMPOSE" -f "$OPS_COMPOSE" \
    -f "$LOCAL_OVERRIDE" "${extra[@]}" "$@"
}

_stack_secret() { od -An -N16 -tx1 /dev/urandom | tr -d ' \n'; }

# Renders the local app + db + ops env into one file (outside tests/out, so the
# collector never sees it), with throwaway passwords. The digest is the local
# image's ID; the override runs the local image by tag. The S3 keys are unused
# here (test_backup.sh has its own local S3), the ntfy topic too (the local
# Alertmanager sends to webhook-sink). Plus the local-only keys of the override:
# Alloy's labels, node-exporter's textfile directory, Prometheus' target files,
# Alertmanager's webhook URL file.
stack_render() {
  local digest
  digest=$(docker image inspect -f '{{.Id}}' "${GAME_IMAGE:-labyrinth-server:dev}")
  mkdir -p "$STACK_ENV_DIR/textfile" "$STACK_ENV_DIR/targets" "$STACK_ENV_DIR/alertmanager"
  chmod 0755 "$STACK_ENV_DIR/textfile" "$STACK_ENV_DIR/targets"
  (
    umask 077
    export DB_APP_PASSWORD DB_OWNER_PASSWORD DB_MONITOR_PASSWORD S3_ACCESS_KEY=unused S3_SECRET_KEY=unused
    export NTFY_TOPIC=unused-locally GRAFANA_ADMIN_USER=s2t-admin GRAFANA_ADMIN_PASSWORD
    DB_APP_PASSWORD=$(_stack_secret)
    DB_OWNER_PASSWORD=$(_stack_secret)
    DB_MONITOR_PASSWORD=$(_stack_secret)
    GRAFANA_ADMIN_PASSWORD=$(_stack_secret)
    {
      python3 "$REPO_ROOT/deploy/scripts/render_env.py" local app --digest "$digest"
      python3 "$REPO_ROOT/deploy/scripts/render_env.py" local db
      python3 "$REPO_ROOT/deploy/scripts/render_env.py" local ops
      printf "%s='%s'\n" ALLOY_ENV local ALLOY_VM laptop \
        LOCAL_TEXTFILE_DIR "$STACK_ENV_DIR/textfile" OPS_TARGETS_DIR "$STACK_ENV_DIR/targets" \
        ALERTMANAGER_URL_FILE "$STACK_ENV_DIR/alertmanager/webhook_url"
    } >"$STACK_ENV_DIR/local.env"
  )
}

# config_json <env file> <compose files...>: the merged configuration as JSON.
config_json() {
  local env_file=$1
  shift
  local args=() f
  for f in "$@"; do args+=(-f "$f"); done
  docker compose -p s2t-cfg --env-file "$env_file" "${args[@]}" config --format json
}

stack_config() {
  local e d="sha256:0000000000000000000000000000000000000000000000000000000000000000"
  test_envs_dir "$STACK_ENV_DIR/envs"
  export DEPLOY_ENVS_DIR="$STACK_ENV_DIR/envs"
  for e in local staging prod; do
    DB_APP_PASSWORD=x python3 "$REPO_ROOT/deploy/scripts/render_env.py" "$e" app --digest "$d" >"$STACK_ENV_DIR/$e.cfg.env"
    DB_APP_PASSWORD=x DB_OWNER_PASSWORD=y DB_MONITOR_PASSWORD=z S3_ACCESS_KEY=a S3_SECRET_KEY=b \
      python3 "$REPO_ROOT/deploy/scripts/render_env.py" "$e" db >>"$STACK_ENV_DIR/$e.cfg.env"
    docker compose -p "s2t-cfg-$e" --env-file "$STACK_ENV_DIR/$e.cfg.env" -f "$APP_COMPOSE" config -q
    echo "config app $e ok"
  done
  # ops (on the ops VM, its own project): Grafana hardening and retention as rendered
  NTFY_TOPIC=t GRAFANA_ADMIN_USER=u GRAFANA_ADMIN_PASSWORD=p \
    python3 "$REPO_ROOT/deploy/scripts/render_env.py" prod ops >"$STACK_ENV_DIR/ops.cfg.env"
  config_json "$STACK_ENV_DIR/ops.cfg.env" "$OPS_COMPOSE" | python3 "$REPO_ROOT/deploy/ops/check_ops_config.py"
  echo "config ops ok"
  # prod: the DB stack alone on db-prod; staging: next to the app stack
  expect_eq "prod postgres network and listen addresses" "host listen_addresses=10.1.2.21,127.0.0.1" \
    "$(config_json "$STACK_ENV_DIR/prod.cfg.env" "$DB_COMPOSE" | python3 -c \
       'import json,sys; s=json.load(sys.stdin)["services"]["postgres"]; print(s.get("network_mode"), [c for c in s["command"] if c.startswith("listen_addresses")][0])')"
  expect_eq "staging postgres networks, ports, pg_hba file" "['labyrinth'] [] pg_hba.staging.conf" \
    "$(config_json "$STACK_ENV_DIR/staging.cfg.env" "$APP_COMPOSE" "$DB_COMPOSE" "$DB_STAGING_COMPOSE" | python3 -c \
       'import json,os,sys; s=json.load(sys.stdin)["services"]["postgres"]; print(sorted(s.get("networks", {})), s.get("ports", []), [os.path.basename(v["source"]) for v in s["volumes"] if v["target"] == "/etc/postgresql/pg_hba.conf"][0])')"
  echo "config db prod/staging ok"
  python3 "$REPO_ROOT/tests/security/compose_audit.py" "$APP_COMPOSE"
  python3 "$REPO_ROOT/tests/security/compose_audit.py" "$DB_COMPOSE"
  python3 "$REPO_ROOT/tests/security/compose_audit.py" "$APP_COMPOSE" "$DB_COMPOSE" "$DB_STAGING_COMPOSE"
  python3 "$REPO_ROOT/tests/security/compose_audit.py" "$OPS_COMPOSE"
  # the local override completes the services of all five files, so it is audited with them
  python3 "$REPO_ROOT/tests/security/compose_audit.py" "$APP_COMPOSE" "$DB_COMPOSE" "$DB_STAGING_COMPOSE" \
    "$AGENTS_COMPOSE" "$OPS_COMPOSE" "$LOCAL_OVERRIDE"
}

# Postgres, then the migration job, as a deploy does it.
stack_db_migrate() {
  stack_render
  stack_compose down -v --remove-orphans >/dev/null 2>&1 || true
  stack_compose up -d --wait --wait-timeout 90 postgres
  DB_CONTAINER=$STACK_PG DB_ENV_FILE="$STACK_ENV_DIR/local.env" "$REPO_ROOT/deploy/db/migrate.sh" local
  # every deploy: the monitor role's password (the init script ran only once)
  DB_CONTAINER=$STACK_PG DB_ENV_FILE="$STACK_ENV_DIR/local.env" "$REPO_ROOT/deploy/db/set_monitor_password.sh" local
  expect_eq "applied migrations" "1 2 3" "$(DB_ASSERT_PG=$STACK_PG DB_ASSERT_USER=postgres db_query \
    "SELECT string_agg(version, ' ' ORDER BY installed_rank) FROM flyway_schema_history WHERE success;")"
}

stack_up() {
  stack_compose up -d --wait --wait-timeout 120 traefik fake-lobby game-1 game-2
  stack_compose ps --format '{{.Service}} {{.State}} {{.Health}}'
  # only the five local services run (no game-3..10)
  expect_eq "running services" "fake-lobby game-1 game-2 postgres traefik" \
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

# A full game on each port, then its record in the stack's Postgres (written by
# labyrinth_app): FINISHED, no snapshot left, one result row per player, one of
# them the AI that took over player 2.
stack_game() {
  local n port
  for n in 1 2; do
    port=$((STACK_PORT_1 + n - 1))
    python3 "$REPO_ROOT/loadtest/smoke/protocol_smoke.py" --url "ws://127.0.0.1:$port/game" --game \
      --name-prefix "smoke-$RUN_ID-g$port" --timeout 120
    DB_ASSERT_PG=$STACK_PG DB_ASSERT_USER=postgres assert_latest_game_finished "local-$n" 2 1
  done
}

# The DB tests, each on its own throwaway DB stack. A failed one keeps its DB for
# the collector; stack_teardown removes it.
_stack_db_test() { KEEP_ON_FAIL=1 RUN_ID=$RUN_ID "$REPO_ROOT/$1"; }
stack_db_roles() { _stack_db_test tests/db/test_roles.sh; }
stack_db_maintenance() { _stack_db_test tests/db/test_maintenance.sh; }
stack_backup_restore() { _stack_db_test tests/backup/test_backup.sh; }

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

# Monitoring agents (deploy/agents): compose config and audit, node-exporter and
# cAdvisor healthy and answering on VM_IP (node-exporter's textfile directory is
# a temp dir, so the laptop gets no /var/lib/node_exporter), then the Alloy
# pipeline test. VM_IP is 127.0.0.2, not 127.0.0.1: on a VM the agents listen on
# the internal address only, so anything that still asks localhost (cAdvisor's
# image health check did, first ops deploy 12.12.) must fail here too.
AGENTS_PROJECT=s2t-agents
AGENTS_IP=127.0.0.2
agents_compose() {
  VM_IP=$AGENTS_IP ALLOY_ENV=local ALLOY_VM=laptop docker compose -p "$AGENTS_PROJECT" \
    -f "$AGENTS_COMPOSE" -f "$STACK_ENV_DIR/agents.override.yml" "$@"
}
stack_agents() {
  mkdir -p "$STACK_ENV_DIR/textfile"
  cat >"$STACK_ENV_DIR/agents.override.yml" <<YML
services:
  node-exporter:
    volumes: !override
      - $STACK_ENV_DIR/textfile:/var/lib/node_exporter/textfile:ro
YML
  python3 "$REPO_ROOT/tests/security/compose_audit.py" "$AGENTS_COMPOSE" "$STACK_ENV_DIR/agents.override.yml"
  agents_compose config -q
  # --wait fails when a container with a health check does not become healthy,
  # exactly as the deploy's `up --wait` on the VM does
  agents_compose up -d --wait --wait-timeout 90 node-exporter cadvisor 2>&1 \
    || { agents_compose ps >&2; echo "agents not healthy with VM_IP=$AGENTS_IP" >&2; return 1; }
  local out="" end=$((SECONDS + 20))
  until out=$(curl -fs "$AGENTS_IP:9100/metrics" | grep '^node_load1 '); do
    [ $SECONDS -lt $end ] || { agents_compose logs node-exporter >&2; echo "node_load1 not served on $AGENTS_IP:9100" >&2; return 1; }
    sleep 1
  done
  echo "$out"
  expect_eq "cAdvisor health on $AGENTS_IP:8080" ok "$(curl -fs "$AGENTS_IP:8080/healthz")"
  agents_compose down -v --remove-orphans
  "$REPO_ROOT/deploy/agents/test_rootfs_metrics.sh"
}
stack_redaction() { "$REPO_ROOT/deploy/agents/alloy/test_redaction.sh"; }

# Removes the env dir (it holds the throwaway DB password) first, then the
# project by its label, which also works when the env file was never written.
stack_teardown() {
  (cd / && VM_IP=127.0.0.1 ALLOY_ENV=x ALLOY_VM=x docker compose -p "$AGENTS_PROJECT" -f "$AGENTS_COMPOSE" down -v --remove-orphans >/dev/null 2>&1) || true
  docker rm -f s2t-red-alloy s2t-red-loki >/dev/null 2>&1 || true
  docker network rm s2t-red-net >/dev/null 2>&1 || true
  [ -z "$STACK_ENV_DIR" ] || rm -rf "$STACK_ENV_DIR"
  (cd / && docker compose -p "$STACK_PROJECT" down -v --remove-orphans)
  docker rm -f s2t-dbr-game s2t-dbr-lobby s2t-dbb-game s2t-dbb-lobby s2t-dbb-s3 >/dev/null 2>&1 || true
  local p
  for p in dbr dbm dbb; do dbs_down "$p"; done
}

level_stack() {
  STACK_ENV_DIR=$(mktemp -d)
  TEARDOWN+=(stack_teardown)
  check stack-compose-config stack_config
  check stack-db-migration-job stack_db_migrate
  check stack-up-healthy stack_up
  check stack-smoke-traefik stack_smoke
  check stack-game-traefik stack_game
  check stack-lobby-entries stack_lobby
  check stack-per-ip-limit stack_limit
  check stack-open-connections-metric stack_metric
  check stack-access-log-no-client stack_access_log
  check stack-db-roles stack_db_roles
  check stack-db-maintenance-r07 stack_db_maintenance
  check stack-backup-restore-r02-r08-s18 stack_backup_restore
  check stack-agents stack_agents
  check stack-log-redaction stack_redaction
}
