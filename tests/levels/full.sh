#!/usr/bin/env bash
# Level full: agents and ops on top of the running stack (level stack), all in
# Compose project s2t-stack (deploy/local/compose.override.yml puts every service
# on the labyrinth network, see there). Checks:
#   - every Prometheus target is up (targets from render_targets.py local);
#   - the WebSocket probe through Traefik gets 101 on both game ports;
#   - the SLI chain: lobby-exporter (fake lobby) + probe + autoscaler metrics
#     (written with the autoscaler's own render_prom into the textfile directory)
#     make labyrinth:joinable:bool{env="local"} 1;
#   - Grafana: no anonymous access, no admin/admin, provisioned dashboards;
#   - Loki has this run's game logs, masked: no test player name of this run;
#   - load: loadtest/k6/game.js with one 2-player game for 60 s through Traefik plays
#     legal turns as fast as the server answers; its thresholds (move response p95
#     < 200 ms, handshake p95 < 1 s, errors < 1 %) are the check;
#   - a real alert reaches the webhook sink (stand-in for ntfy.sh) with only
#     alertname, severity, env and instance: the autoscaler file reports local-2
#     running but unhealthy, so ContainerUnhealthy fires after its 2 minutes.
# Without level stack before it (--only), it brings the stack up itself.
# shellcheck source-path=SCRIPTDIR

FULL_PROM=http://127.0.0.1:19090
FULL_LOKI=http://127.0.0.1:3100
FULL_GRAFANA=http://127.0.0.1:3000
FULL_SERVICES=(node-exporter cadvisor alloy postgres-exporter prometheus alertmanager blackbox lobby-exporter loki grafana webhook-sink)
FULL_START=""

if ! declare -F stack_compose >/dev/null; then
  # shellcheck source=stack.sh
  source "$LEVELS_DIR/stack.sh"
fi

# prom_query <promql>: the instant vector as "labels value" lines, sorted.
prom_query() {
  curl -fsG "$FULL_PROM/api/v1/query" --data-urlencode "query=$1" | python3 -c '
import json, sys
for r in json.load(sys.stdin)["data"]["result"]:
    m = r["metric"]
    print(",".join(f"{k}={m[k]}" for k in sorted(m) if k != "__name__"), r["value"][1])' | sort
}

# wait_for <seconds> <description> <function>: until the function succeeds.
wait_for() {
  local end=$((SECONDS + $1)) what=$2
  shift 2
  until "$@"; do
    [ "$SECONDS" -lt "$end" ] || { echo "timed out after the wait for: $what" >&2; return 1; }
    sleep 3
  done
}

full_stack_up() {
  stack_db_migrate
  stack_up
}

# The autoscaler's metric file for local-1 (healthy) and local-2 (running,
# unhealthy), written by its own render_prom.
_full_autoscaler_file() {
  python3 - "$REPO_ROOT" "$STACK_ENV_DIR/textfile/autoscaler.prom" <<'PY'
import os, sys
sys.path.insert(0, os.path.join(sys.argv[1], "deploy", "app", "autoscaler"))
import autoscaler
inst = [autoscaler.Instance(1, True, "healthy", None, 0), autoscaler.Instance(2, True, "unhealthy", None, 0)]
tmp = sys.argv[2] + ".tmp"
open(tmp, "w").write(autoscaler.render_prom("local", inst))
os.chmod(tmp, 0o644)
os.replace(tmp, sys.argv[2])
PY
}

# Alloy reads only the stack's own containers' logs locally (the laptop's
# Docker root holds other projects' logs too): one bind mount per container log
# directory, in an extra override file.
_full_alloy_override() {
  local f="$STACK_ENV_DIR/full.override.yml" c dir
  {
    echo "services:"
    echo "  alloy:"
    echo "    volumes: !override"
    echo "      - ../agents/alloy/config.alloy:/etc/alloy/config.alloy:ro"
    echo "      - alloy-data:/alloy-data"
    for c in $(stack_compose ps -q game-1 game-2 traefik fake-lobby postgres); do
      dir=$(dirname "$(docker inspect -f '{{.LogPath}}' "$c")")
      echo "      - $dir:/var/lib/docker/containers/$(basename "$dir"):ro"
    done
  } >"$f"
}

full_up() {
  python3 "$REPO_ROOT/deploy/scripts/render_targets.py" "$STACK_ENV_DIR/targets" local --no-ops
  ALERT_WEBHOOK_URL=http://webhook-sink:9000/alertmanager \
    "$REPO_ROOT/deploy/ops/render_webhook_url.sh" "$STACK_ENV_DIR/alertmanager/webhook_url"
  _full_autoscaler_file
  _full_alloy_override
  stack_compose up -d --wait --wait-timeout 120 "${FULL_SERVICES[@]}"
  stack_compose ps --format '{{.Service}} {{.State}} {{.Health}}'
}

_full_targets_up() {
  FULL_TARGETS=$(curl -fsS "$FULL_PROM/api/v1/targets?state=active" | python3 -c '
import json, sys
for t in json.load(sys.stdin)["data"]["activeTargets"]:
    print(t["labels"]["job"], t["labels"].get("instance"), t["health"], t.get("lastError", ""))' | sort)
  [ -n "$FULL_TARGETS" ] && ! grep -qv ' up ' <<<"$FULL_TARGETS"
}
full_targets() {
  local want="alertmanager alloy blackbox cadvisor game_probe lobby loki node postgres prometheus traefik"
  wait_for 90 "every target up" _full_targets_up || { echo "$FULL_TARGETS" >&2; return 1; }
  echo "$FULL_TARGETS"
  expect_eq "scrape jobs" "$want" "$(awk '{print $1}' <<<"$FULL_TARGETS" | sort -u | xargs)"
  expect_eq "game probe targets" "local-1 local-2" "$(awk '$1 == "game_probe" {print $2}' <<<"$FULL_TARGETS" | xargs)"
  # the monitor role's password (set_monitor_password.sh) works: the exporter is logged in
  expect_eq "pg_up" "1" "$(prom_query 'pg_up' | awk '{print $2}')"
}

# probe_success 1 means blackbox read a line matching ^HTTP/1.1 101. Negative
# control on the same Traefik: game port 3 is open (entry point) but has no game
# behind it locally (INSTANCE_COUNT 2: no router, Traefik answers 404; in
# production a stopped game answers 502), so the probe must fail while a
# TCP-only check would pass.
_bb_probe() {
  docker exec "$STACK_PROJECT-blackbox-1" wget -qO- "http://127.0.0.1:9115/probe?target=traefik:$1&module=ws_handshake" \
    | sed -n "s/^\($2\) //p"
}
full_probe() {
  local port code
  expect_eq "probe_success per instance" "env=local,instance=local-1,job=game_probe 1 env=local,instance=local-2,job=game_probe 1" \
    "$(prom_query 'probe_success' | xargs)"
  for port in "$STACK_PORT_1" "$STACK_PORT_2"; do
    expect_eq "probe traefik:$port (101 expected)" 1 "$(_bb_probe "$port" probe_success)"
    echo "traefik:$port answered HTTP/1.1 101"
  done
  port=$((STACK_PORT_1 + 2))
  code=$(curl -s -o /dev/null -w '%{http_code}' "http://127.0.0.1:$port/game")
  case $code in
    4??|5??) echo "Traefik answers $code on game port $port (no game behind it)" ;;
    *) echo "expected an HTTP error from Traefik on game port $port, got [$code]" >&2; return 1 ;;
  esac
  expect_eq "probe traefik:$port without a game container" 0 "$(_bb_probe "$port" probe_success)"
  echo "traefik:$port (no game behind Traefik): probe fails, as it must"
}

_full_joinable() { [ "$(prom_query 'labyrinth:joinable:bool{env="local"}' | awk '{print $2}')" = 1 ]; }
full_sli() {
  # the autoscaler's instance="N" became local-N (relabelling), the join partner of the probe
  expect_eq "labyrinth_instance_running" "env=local,instance=local-1,job=node,vm=laptop 1 env=local,instance=local-2,job=node,vm=laptop 1" \
    "$(prom_query 'labyrinth_instance_running' | xargs)"
  expect_eq "lobby-exporter: local instances in the fake lobby with status LOBBY" "local-1 local-2" \
    "$(prom_query 'labyrinth_instance_in_lobby == 1 and on (env, instance) labyrinth_instance_status{status="LOBBY"} == 1' \
       | sed -n 's/.*instance=\([^,]*\).*/\1/p' | xargs)"
  wait_for 45 'labyrinth:joinable:bool{env="local"} = 1' _full_joinable \
    || { echo "joinable: [$(prom_query 'labyrinth:joinable:bool')]" >&2; return 1; }
  echo "labyrinth:joinable:bool{env=\"local\"} = 1"
}

# Basic auth is off (GF_AUTH_BASIC_ENABLED=false): the API is used with a session
# from POST /login, as the browser does.
full_grafana() {
  local user pw code jar="$STACK_ENV_DIR/grafana.cookies"
  user=$(sed -n "s/^GRAFANA_ADMIN_USER='\(.*\)'$/\1/p" "$STACK_ENV_DIR/local.env")
  pw=$(sed -n "s/^GRAFANA_ADMIN_PASSWORD='\(.*\)'$/\1/p" "$STACK_ENV_DIR/local.env")
  expect_eq "basic auth with the admin's password" 401 \
    "$(printf 'user = "%s:%s"\n' "$user" "$pw" | curl -s -o /dev/null -w '%{http_code}' -K - "$FULL_GRAFANA/api/search")"
  expect_eq "anonymous dashboard request" 401 \
    "$(curl -s -o /dev/null -w '%{http_code}' "$FULL_GRAFANA/api/dashboards/uid/labyrinth-overview")"
  code=$(curl -s -o /dev/null -w '%{http_code}' -H 'Content-Type: application/json' \
    -d '{"user":"admin","password":"admin"}' "$FULL_GRAFANA/login")
  expect_eq "login admin/admin" 401 "$code"
  # the password goes to curl on stdin (-d @-), not on its command line
  printf '{"user":"%s","password":"%s"}' "$user" "$pw" \
    | curl -fsS -o /dev/null -c "$jar" -H 'Content-Type: application/json' -d @- "$FULL_GRAFANA/login"
  expect_eq "provisioned dashboards" "labyrinth-overview labyrinth-slo" \
    "$(curl -fsS -b "$jar" "$FULL_GRAFANA/api/search?type=dash-db" | python3 -c 'import json,sys; print(" ".join(sorted(d["uid"] for d in json.load(sys.stdin))))')"
  # read-only: saving over a provisioned dashboard is refused
  code=$(curl -s -o /dev/null -w '%{http_code}' -b "$jar" -H 'Content-Type: application/json' \
    -d '{"dashboard":{"uid":"labyrinth-slo","title":"changed"},"overwrite":true}' "$FULL_GRAFANA/api/dashboards/db")
  expect_eq "overwriting a provisioned dashboard" 400 "$code"
  expect_eq "data sources" "loki prometheus" \
    "$(curl -fsS -b "$jar" "$FULL_GRAFANA/api/datasources" | python3 -c 'import json,sys; print(" ".join(sorted(d["uid"] for d in json.load(sys.stdin))))')"
}

# loki_lines <logql>: the stored lines since the stack came up.
loki_lines() {
  curl -fsG "$FULL_LOKI/loki/api/v1/query_range" --data-urlencode "query=$1" --data-urlencode limit=5000 \
    --data-urlencode "start=$(( FULL_START - 3600 ))000000000" --data-urlencode "end=$(( $(date +%s) + 60 ))000000000" \
    | python3 -c 'import json,sys
for s in json.load(sys.stdin)["data"]["result"]:
    for _, l in s["values"]: print(l)'
}
_full_loki_has_masked() {
  FULL_LOKI_OUT=$(loki_lines "{env=\"local\",container=~\"$STACK_PROJECT-game-[0-9]+-1\"}")
  grep -qF '***' <<<"$FULL_LOKI_OUT"
}
full_loki() {
  # a fresh game while Alloy runs: its log lines carry this run's names
  python3 "$REPO_ROOT/loadtest/smoke/protocol_smoke.py" --url "ws://127.0.0.1:$STACK_PORT_1/game" --game \
    --name-prefix "smoke-$RUN_ID-l" --timeout 120
  wait_for 60 "masked game log lines in Loki" _full_loki_has_masked \
    || { echo "Loki has $(wc -l <<<"$FULL_LOKI_OUT") game line(s), none masked" >&2; return 1; }
  sleep 5
  FULL_LOKI_OUT=$(loki_lines "{env=\"local\",container=~\"$STACK_PROJECT-game-[0-9]+-1\"}")
  echo "Loki: $(wc -l <<<"$FULL_LOKI_OUT") game log line(s) of this run, $(grep -cF '***' <<<"$FULL_LOKI_OUT") masked"
  expect_eq "Loki lines with a test player name of this run (smoke-$RUN_ID)" 0 \
    "$(grep -cF "smoke-$RUN_ID" <<<"$FULL_LOKI_OUT" || true)"
  expect_eq "Loki lines with a smoke- name" 0 "$(grep -c 'smoke-[0-9]' <<<"$FULL_LOKI_OUT" || true)"
  # control: the raw Docker log of the same container does have the names
  [ "$(docker logs "$(stack_compose ps -q game-1)" 2>&1 | grep -cF "smoke-$RUN_ID")" -gt 0 ] \
    || { echo "expected this run's names in the raw docker log of game-1 (control), found none" >&2; return 1; }
}

# One game (2 players, game port 1) for 60 s; the summary goes to the run's folder.
full_load() {
  cd "$REPO_ROOT" || return
  k6 run --quiet --summary-export "$OUT_DIR/k6-game.json" \
    -e TARGET=127.0.0.1 -e PORTS="$STACK_PORT_1" -e GAMES=1 -e DURATION=60 loadtest/k6/game.js
}

_full_sink_alert() {
  local logs
  logs=$(docker logs "$STACK_PROJECT-webhook-sink-1" 2>/dev/null || true)
  FULL_SINK=$(grep -m1 '"ContainerUnhealthy"' <<<"$logs" || true)
  [ -n "$FULL_SINK" ]
}
full_alert() {
  local left=$((FULL_START + 300 - $(date +%s)))
  [ "$left" -gt 30 ] || left=30
  expect_eq "webhook_url file: mode, owner, URL" "600 65534 http://webhook-sink:9000/alertmanager" \
    "$(docker exec "$STACK_PROJECT-alertmanager-1" sh -c 'stat -c "%a %u" /etc/alertmanager/webhook_url; cat /etc/alertmanager/webhook_url' | xargs)"
  # the URL is in no container environment (the topic would be in Config.Env)
  expect_eq "Alertmanager environment entries with a URL" 0 \
    "$(docker inspect -f '{{range .Config.Env}}{{println .}}{{end}}' "$STACK_PROJECT-alertmanager-1" | grep -c '://' || true)"
  wait_for "$left" "ContainerUnhealthy at the webhook sink" _full_sink_alert \
    || { echo "ALERTS: [$(prom_query 'ALERTS')]" >&2; docker logs "$STACK_PROJECT-webhook-sink-1" >&2; return 1; }
  echo "after $(( $(date +%s) - FULL_START ))s: $FULL_SINK"
  expect_eq "notification content (labels; annotations)" \
    "alertname=ContainerUnhealthy,env=local,instance=local-2,severity=warning; summary=ContainerUnhealthy local local-2" \
    "$(python3 -c '
import json, sys
a = [x for x in json.loads(sys.argv[1])["body"]["alerts"] if x["labels"]["alertname"] == "ContainerUnhealthy"][0]
print(",".join(f"{k}={v}" for k, v in sorted(a["labels"].items())) + "; " +
      ",".join(f"{k}={v}" for k, v in sorted(a["annotations"].items())))' "$FULL_SINK")"
}

# State shared by the checks is set here, outside check's subshells.
level_full() {
  if [ -z "$STACK_ENV_DIR" ]; then
    STACK_ENV_DIR=$(mktemp -d)
    TEARDOWN+=(stack_teardown)
    check full-stack-up full_stack_up
  fi
  FULL_START=$(date +%s)
  STACK_EXTRA_FILES=("$STACK_ENV_DIR/full.override.yml")
  check full-ops-up full_up
  check full-targets-up full_targets
  check full-probe-101 full_probe
  check full-sli-joinable full_sli
  check full-grafana-locked-down full_grafana
  check full-loki-masked-logs full_loki
  check full-load-k6 full_load
  check full-alert-at-sink full_alert
}
