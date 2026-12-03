#!/usr/bin/env bash
# Shared helpers of the fault scripts in tests/faults/ (sourced, not run).
#
# Every fault script works against the local stack of level full (Compose project
# s2t-stack: app + db + agents + ops, fake lobby, webhook sink). If STACK_ENV_DIR
# names the env dir of a running stack (tests/levels/faults.sh exports it), the
# script uses that stack; otherwise it brings the stack up with the helpers of
# tests/levels/stack.sh and full.sh and removes it at the end
# (FAULTS_KEEP_STACK=1 keeps it and prints the env dir for the next script).
#
# A script calls faults_begin <ID> <title> <criterion> first: from then on its
# output also goes to the evidence file <EVIDENCE_DIR>/<YYYY-MM-DD>_<ID>.txt (one
# block per run, appended, so failed runs stay), with the command, UTC start and
# end, git SHA, image digest and the conditions. faults_end <PASS|FAIL> closes
# the block. Its EXIT trap runs fault_cleanup (if defined), puts the stack back
# into its baseline (faults_baseline) and removes the script's temp files.
# shellcheck source-path=SCRIPTDIR

FAULT_CMD=${FAULT_CMD:-$0${*:+ $*}}
FAULTS_HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
_faults_env=${STACK_ENV_DIR:-}
# shellcheck source=../lib/common.sh
source "$FAULTS_HERE/../lib/common.sh"
# shellcheck source=../lib/tools.sh
source "$FAULTS_HERE/../lib/tools.sh"
LEVELS_DIR="$REPO_ROOT/tests/levels"
# shellcheck source=../levels/stack.sh
source "$LEVELS_DIR/stack.sh"
# shellcheck source=../levels/full.sh
source "$LEVELS_DIR/full.sh"
STACK_ENV_DIR=$_faults_env

EVIDENCE_DIR=${EVIDENCE_DIR:-$REPO_ROOT/cloud-project/stufe2/evidence}
FAULTS_OWN_STACK=0
FAULTS_TMP=""
FAULT_ID=""
FAULT_VERDICT=""
FAULT_EV=""
# shellcheck disable=SC2034 # used by the fault scripts
SMOKE="$REPO_ROOT/loadtest/smoke/protocol_smoke.py"
# shellcheck disable=SC2034 # used by the fault scripts
GAME1_URL="ws://127.0.0.1:$STACK_PORT_1/game"
# shellcheck disable=SC2034 # used by the fault scripts
GAME2_URL="ws://127.0.0.1:$STACK_PORT_2/game"

# now: epoch seconds with milliseconds.
now() { date +%s.%3N; }
# secs <from> <to>: seconds between two `now` values, 2 decimals.
secs() { awk -v a="$1" -v b="$2" 'BEGIN { printf "%.2f", b - a }'; }
# lt <a> <b>: true if a < b (decimals).
lt() { awk -v a="$1" -v b="$2" 'BEGIN { exit !(a < b) }'; }
utc() { date -u +%Y-%m-%dT%H:%M:%SZ; }
say() { printf '[%s] %s\n' "$(date -u +%H:%M:%S)" "$*"; }

# ct <service>: container name of a stack service.
ct() { if [ "$1" = postgres ]; then echo "$STACK_PG"; else echo "$STACK_PROJECT-$1-1"; fi; }

health() { docker inspect -f '{{if .State.Health}}{{.State.Health.Status}}{{else}}none{{end}}' "$(ct "$1")" 2>/dev/null || echo missing; }
state() { docker inspect -f '{{.State.Status}}' "$(ct "$1")" 2>/dev/null || echo missing; }
restarts() { docker inspect -f '{{.RestartCount}}' "$(ct "$1")" 2>/dev/null || echo -1; }

# wait_health <service> <status> <timeout s>: polls every 0.25 s; prints the epoch
# when the status was seen, fails on timeout.
wait_health() {
  local svc=$1 want=$2 end
  end=$(awk -v t="$3" -v n="$(now)" 'BEGIN { printf "%.3f", n + t }')
  while lt "$(now)" "$end"; do
    if [ "$(health "$svc")" = "$want" ]; then now; return 0; fi
    sleep 0.25
  done
  echo "expected $svc health [$want] within $3s, actual [$(health "$svc")]" >&2
  return 1
}

# wait_routable <url> <timeout s> [<container> <restart count before the crash>]:
# first WebSocket 101 through Traefik (handshake only, no CONNECT, closed right
# away); polls every 0.5 s and prints the epoch. With a container, it first waits
# until the crash has taken effect: the container's restart count has risen above
# the given value, or a handshake fails. A handshake that still reaches the dying
# JVM in the first moments after the signal would otherwise count as "routable".
wait_routable() {
  python3 - "$@" <<'PY'
import os, subprocess, sys, time
sys.path.insert(0, os.path.join(os.environ["REPO_ROOT"], "loadtest", "smoke"))
import protocol_smoke as ps
url, timeout = sys.argv[1], float(sys.argv[2])
end = time.time() + timeout

def handshake(t):
    try:
        c = ps.WSConnection(url, timeout=t)
    except (OSError, ps.SmokeFailure):
        return None
    at = time.time()
    c.close(wait=0.2)
    return at

if len(sys.argv) > 4:
    ct, before = sys.argv[3], int(sys.argv[4])
    while True:
        r = subprocess.run(["docker", "inspect", "-f", "{{.RestartCount}}", ct], capture_output=True, text=True)
        if r.returncode == 0 and r.stdout.strip().isdigit() and int(r.stdout) > before:
            break
        if handshake(1) is None:
            break
        if time.time() >= end:
            print(f"the crash of {ct} never took effect within {timeout:.0f}s (restart count {r.stdout.strip()}, handshakes ok)", file=sys.stderr)
            sys.exit(1)
        time.sleep(0.1)
while time.time() < end:
    at = handshake(2)
    if at is not None:
        print(f"{at:.3f}")
        sys.exit(0)
    time.sleep(0.5)
print(f"not routable within {timeout:.0f}s: {url}", file=sys.stderr)
sys.exit(1)
PY
}

# k6_cleanup: kills the script's background jobs and removes k6 containers that
# outlived them (the image-based k6 runs in a container named s2t-k6-*).
k6_cleanup() {
  jobs -p | xargs -r kill 2>/dev/null || true
  docker ps -q -f name=s2t-k6- | xargs -r docker rm -f >/dev/null 2>&1 || true
}
export REPO_ROOT

# Alerts: alert_state <alertname> [<label regex on the label string>] -> firing,
# pending or none (from Prometheus' /api/v1/alerts).
alert_state() {
  curl -fsS "$FULL_PROM/api/v1/alerts" | python3 -c '
import json, re, sys
name, rx = sys.argv[1], re.compile(sys.argv[2] if len(sys.argv) > 2 else "")
st = "none"
for a in json.load(sys.stdin)["data"]["alerts"]:
    labels = ",".join(f"{k}={v}" for k, v in sorted(a["labels"].items()))
    if a["labels"].get("alertname") == name and rx.search(labels):
        st = "firing" if a["state"] == "firing" or st == "firing" else a["state"]
print(st)' "$@"
}

# wait_alert <alertname> <state> <timeout s> [label regex]: prints the epoch.
wait_alert() {
  local name=$1 want=$2 end=$((SECONDS + $3)) rx=${4:-}
  while [ "$SECONDS" -lt "$end" ]; do
    if [ "$(alert_state "$name" "$rx")" = "$want" ]; then now; return 0; fi
    sleep 2
  done
  echo "expected alert $name [$want] within $3s, actual [$(alert_state "$name" "$rx")]" >&2
  return 1
}

# sink_alert <alertname> <since epoch> [label regex]: the first firing
# notification for it that the webhook sink received after <since>, as
# "<epoch received> <labels>" (the receive time is Docker's timestamp of the
# sink's log line), or nothing.
sink_alert() {
  docker logs --timestamps --since "${2%.*}" "$(ct webhook-sink)" 2>/dev/null | python3 -c '
import json, re, sys
from datetime import datetime
name, since, rx = sys.argv[1], float(sys.argv[2]), re.compile(sys.argv[3] if len(sys.argv) > 3 else "")
for line in sys.stdin:
    ts, _, rest = line.partition(" ")
    try:
        body = json.loads(rest)["body"]
        # RFC 3339 with nanoseconds: keep microseconds for fromisoformat
        m = re.match(r"(.*T\d\d:\d\d:\d\d)(\.\d+)?(Z|[+-]\d\d:\d\d)$", ts)
        at = datetime.fromisoformat(m.group(1) + (m.group(2) or "")[:7] + m.group(3).replace("Z", "+00:00")).timestamp()
    except (ValueError, KeyError, TypeError, AttributeError):
        continue
    if at < since:
        continue
    for a in body.get("alerts", []):
        labels = ",".join(f"{k}={v}" for k, v in sorted(a["labels"].items()))
        if a["labels"].get("alertname") == name and a.get("status") == "firing" and rx.search(labels):
            print(f"{at:.3f} {labels}")
            sys.exit(0)' "$1" "$2" "${3:-}"
}

# wait_sink <alertname> <since epoch> <timeout s> [label regex]: polls every 2 s;
# prints the epoch at which the sink received the notification (not the time of
# the poll that found it).
wait_sink() {
  local end=$((SECONDS + $3)) got
  while [ "$SECONDS" -lt "$end" ]; do
    got=$(sink_alert "$1" "$2" "${4:-}")
    if [ -n "$got" ]; then say "webhook sink: $1 ${got#* }" >&2; echo "${got%% *}"; return 0; fi
    sleep 2
  done
  echo "expected a $1 notification at the webhook sink within $3s, got none" >&2
  return 1
}

# The autoscaler of deploy/app/autoscaler, run against the local stack: its
# `docker compose -p <project> ...` calls find the stack's files and env file
# through COMPOSE_FILE / COMPOSE_ENV_FILES (Compose reads both from the
# environment), its state, pause file and metric file live in the env dir.
# Settings come from the caller's environment (MIN_FREE, MIN_RUNNING,
# MAX_INSTANCES, IDLE_BEFORE_STOP, UNHEALTHY_BEFORE_RESTART, LOBBY_URL,
# METRICS_URL); the defaults are the production values with MAX_INSTANCES 2
# (the local stack has two game containers behind Traefik).
autoscaler() {
  local files="$APP_COMPOSE:$DB_COMPOSE:$DB_STAGING_COMPOSE:$AGENTS_COMPOSE:$OPS_COMPOSE:$LOCAL_OVERRIDE" f
  for f in "${STACK_EXTRA_FILES[@]}"; do files="$files:$f"; done
  mkdir -p "$STACK_ENV_DIR/autoscaler-state"
  COMPOSE_FILE=$files COMPOSE_ENV_FILES="$STACK_ENV_DIR/local.env" DB_CONTAINER=$STACK_PG \
    COMPOSE_PROJECT=$STACK_PROJECT AUTOSCALER_ENV=local \
    AUTOSCALER_STATE_DIR="$STACK_ENV_DIR/autoscaler-state" \
    AUTOSCALER_PAUSE_FILE="$STACK_ENV_DIR/autoscaler.pause" \
    AUTOSCALER_PROM_FILE="$STACK_ENV_DIR/textfile/autoscaler.prom" \
    NAME_PREFIX="Team02 Local #" PUBLIC_HOST=127.0.0.1 BASE_PORT="$STACK_PORT_1" \
    LOBBY_URL=${LOBBY_URL:-http://127.0.0.1:8080/servers} \
    METRICS_URL=${METRICS_URL:-http://127.0.0.1:8899/metrics} \
    MIN_FREE=${MIN_FREE:-2} MIN_RUNNING=${MIN_RUNNING:-2} MAX_INSTANCES=${MAX_INSTANCES:-2} \
    IDLE_BEFORE_STOP=${IDLE_BEFORE_STOP:-300} UNHEALTHY_BEFORE_RESTART=${UNHEALTHY_BEFORE_RESTART:-30} \
    python3 "$REPO_ROOT/deploy/app/autoscaler/autoscaler.py" "$@"
}

# The metric file the autoscaler writes (node-exporter textfile), as the real
# autoscaler would write it for both instances running and healthy. Level full
# leaves a file that reports local-2 unhealthy (its alert test).
faults_autoscaler_file() {
  python3 - "$REPO_ROOT" "$STACK_ENV_DIR/textfile/autoscaler.prom" <<'PY'
import os, sys
sys.path.insert(0, os.path.join(sys.argv[1], "deploy", "app", "autoscaler"))
import autoscaler
inst = [autoscaler.Instance(1, True, "healthy", None, 0), autoscaler.Instance(2, True, "healthy", None, 0)]
tmp = sys.argv[2] + ".tmp"
open(tmp, "w").write(autoscaler.render_prom("local", inst))
os.chmod(tmp, 0o644)
os.replace(tmp, sys.argv[2])
PY
}

# Alloy reads one log directory per container (level full's override); a
# recreated container has a new directory, so the override is rendered again and
# Alloy recreated when the set changed.
faults_refresh_alloy() {
  local f="$STACK_ENV_DIR/full.override.yml" old=""
  [ -f "$f" ] && old=$(cat "$f")
  _full_alloy_override
  if [ "$old" != "$(cat "$f")" ]; then
    say "container set changed: Alloy gets the new log directories"
    stack_compose up -d --no-deps --wait --wait-timeout 60 alloy >/dev/null 2>&1
  fi
}

# faults_baseline: Postgres, fake lobby, Traefik, game-1 and game-2 as Compose
# defines them (a container changed by a fault, e.g. with an override file, is
# recreated), all healthy; game-3..10 stopped; the autoscaler file reports both
# healthy; Alloy follows the current containers.
faults_baseline() {
  local s
  for s in game-1 game-2; do
    [ "$(state "$s")" != paused ] || docker unpause "$(ct "$s")" >/dev/null
    # Compose's --wait fails at once on an unhealthy container
    [ "$(health "$s")" != unhealthy ] || docker restart "$(ct "$s")" >/dev/null
  done
  stack_compose up -d --no-deps --wait --wait-timeout 120 postgres fake-lobby traefik game-1 game-2 >/dev/null 2>&1 \
    || { stack_compose ps -a >&2; return 1; }
  local extra
  extra=$(stack_compose ps --format '{{.Service}}' | grep -E '^game-([3-9]|10)$' || true)
  # shellcheck disable=SC2086 # one service name per word
  [ -z "$extra" ] || stack_compose stop $extra >/dev/null 2>&1
  faults_autoscaler_file
  faults_refresh_alloy
}

# Brings the stack up (as level full does) unless STACK_ENV_DIR names one that runs.
faults_ensure_stack() {
  if [ -n "$STACK_ENV_DIR" ] && [ -f "$STACK_ENV_DIR/local.env" ]; then
    [ -f "$STACK_ENV_DIR/full.override.yml" ] && STACK_EXTRA_FILES=("$STACK_ENV_DIR/full.override.yml")
    if [ "$(state prometheus)" = running ]; then
      FULL_START=$(docker inspect -f '{{.State.StartedAt}}' "$(ct prometheus)" | xargs -I{} date -d {} +%s)
      return 0
    fi
  fi
  say "no running stack: bringing it up (level stack + full helpers)"
  STACK_ENV_DIR=$(mktemp -d)
  FAULTS_OWN_STACK=1
  full_stack_up
  FULL_START=$(date +%s)
  STACK_EXTRA_FILES=("$STACK_ENV_DIR/full.override.yml")
  full_up
  wait_for 120 "every target up" _full_targets_up
}

_faults_exit() {
  local rc=$?
  trap - EXIT INT TERM
  set +e
  if declare -F fault_cleanup >/dev/null; then fault_cleanup; fi
  if [ -n "$STACK_ENV_DIR" ] && [ "$FAULTS_OWN_STACK" -eq 0 ] || [ "${FAULTS_KEEP_STACK:-0}" = 1 ]; then
    faults_baseline || say "WARNING: the stack is not back in its baseline"
  fi
  if [ -n "$FAULT_ID" ] && [ -z "$FAULT_VERDICT" ]; then
    faults_end FAIL "script stopped early (exit $rc)"
    rc=1
  fi
  [ -z "$FAULTS_TMP" ] || rm -rf "$FAULTS_TMP"
  if [ "$FAULTS_OWN_STACK" -eq 1 ]; then
    if [ "${FAULTS_KEEP_STACK:-0}" = 1 ]; then
      echo "stack kept: export STACK_ENV_DIR=$STACK_ENV_DIR"
    else
      stack_teardown >/dev/null 2>&1
    fi
  fi
  exit "$rc"
}

# faults_begin <ID> <title> <criterion>: stack, baseline, evidence block header.
faults_begin() {
  FAULT_ID=$1
  trap _faults_exit EXIT
  trap 'exit 130' INT
  trap 'exit 143' TERM
  # inside the repo (tests/out, git-ignored): the k6 container sees only the repo
  FAULTS_TMP=$(mktemp -d "$OUT_DIR/fault.XXXXXX")
  faults_ensure_stack
  faults_baseline
  mkdir -p "$EVIDENCE_DIR"
  FAULT_EV="$EVIDENCE_DIR/$(date -u +%F)_$1.txt"
  if [ ! -s "$FAULT_EV" ]; then
    printf '%s: %s\n%s\n\nCriterion and negative control: evidence/INDEX.md, entry %s.\n' \
      "$1" "$2" "$(printf '=%.0s' $(seq 1 $((${#1} + ${#2} + 2))))" "$1" >"$FAULT_EV"
  fi
  local sha dirty digest
  sha=$(git -C "$REPO_ROOT" rev-parse --short HEAD)
  dirty=""
  if [ -n "$(git -C "$REPO_ROOT" status --porcelain --untracked-files=no -- . ':!cloud-project')" ]; then
    dirty=" + uncommitted changes"
  fi
  digest=$(docker image inspect -f '{{.Id}}' "${GAME_IMAGE:-labyrinth-server:dev}")
  {
    echo
    echo "------------------------------------------------------------------------"
    echo "Run $(utc) ($1, RUN_ID $RUN_ID)"
    echo "Command:   $FAULT_CMD"
    echo "Criterion: $3"
    echo "Git:       $sha$dirty"
    echo "Image:     labyrinth-server:dev $digest"
    echo "Stack:     Compose project $STACK_PROJECT (app + db + agents + ops, fake lobby, webhook sink),"
    echo "           game containers: $(docker inspect -f '{{.Name}} cpus={{.HostConfig.NanoCpus}} mem={{.HostConfig.Memory}}' \
      "$(ct game-1)" "$(ct game-2)" | sed 's#^/##; s/cpus=500000000/cpus=0.5/; s/cpus=1000000000/cpus=1.0/; s/mem=314572800/mem_limit=300m/' | xargs)"
    echo "Host:      $(nproc) CPUs, $(awk '/MemAvailable/ {printf "%d MiB", $2/1024}' /proc/meminfo) available at start;" \
      "load source: scripts and k6 on the same host, through Traefik on 127.0.0.1"
    echo
  } >>"$FAULT_EV"
  exec > >(tee -a "$FAULT_EV") 2>&1
}

# faults_end <PASS|FAIL> [note]
faults_end() {
  FAULT_VERDICT=$1
  echo
  echo "End:     $(utc)"
  echo "Verdict: $1${2:+ ($2)}"
}

# criterion <text> <command...>: runs the command; prints ok/FAIL with the text and
# collects failed criteria in FAULT_FAILS.
FAULT_FAILS=()
criterion() {
  local what=$1
  shift
  if "$@"; then
    echo "  ok    $what"
  else
    echo "  FAIL  $what"
    FAULT_FAILS+=("$what")
  fi
}

# faults_verdict: PASS if no criterion failed; exit code accordingly.
faults_verdict() {
  if [ ${#FAULT_FAILS[@]} -eq 0 ]; then
    faults_end PASS "${1:-}"
    return 0
  fi
  faults_end FAIL "failed: $(IFS=';'; echo "${FAULT_FAILS[*]}")"
  return 1
}

# override_file <name> <yaml>: an extra Compose file in the script's temp dir.
override_file() {
  local f="$FAULTS_TMP/$1.yml"
  printf '%s\n' "$2" >"$f"
  echo "$f"
}

# compose_with <override file> <compose args...>: the stack plus one override.
compose_with() {
  local f=$1
  shift
  STACK_EXTRA_FILES+=("$f")
  stack_compose "$@"
  local rc=$?
  unset 'STACK_EXTRA_FILES[-1]'
  return "$rc"
}

# latest_game <instance-id>: "<id> <status>" of the instance's latest game.
latest_game() {
  DB_ASSERT_PG=$STACK_PG DB_ASSERT_USER=postgres db_query \
    "SELECT g.id || ' ' || g.status FROM game g WHERE g.instance_id = :'iid' ORDER BY g.started_at DESC LIMIT 1;" -v iid="$1"
}

# wait_file <path> <timeout s>: until the file exists.
wait_file() {
  local end=$((SECONDS + $2))
  until [ -e "$1" ]; do
    [ "$SECONDS" -lt "$end" ] || { echo "expected $1 within $2s" >&2; return 1; }
    sleep 0.1
  done
}

# wait_game <instance-id> <status> <timeout s>: until the latest game has the status;
# prints its id.
wait_game() {
  local end=$((SECONDS + $3)) g=""
  while [ "$SECONDS" -lt "$end" ]; do
    g=$(latest_game "$1" 2>/dev/null || true)
    if [ "${g#* }" = "$2" ]; then echo "${g% *}"; return 0; fi
    sleep 0.3
  done
  echo "expected the latest game of $1 to be $2 within $3s, actual [$g]" >&2
  return 1
}

# db_status <game id>: "<status> snapshots=N results=N" of one game.
db_status() {
  DB_ASSERT_PG=$STACK_PG DB_ASSERT_USER=postgres db_query "SELECT g.status
    || ' snapshots=' || (SELECT count(*) FROM game_snapshot s WHERE s.game_id = g.id)
    || ' results=' || (SELECT count(*) FROM player_result r WHERE r.game_id = g.id)
    FROM game g WHERE g.id = :'gid';" -v gid="$1"
}

# crash <service>: the JVM (PID 1) aborts on SIGSEGV like a real crash; SIGKILL from
# inside the namespace would be ignored, `docker kill` would count as a manual stop.
crash() { docker exec "$(ct "$1")" bash -c 'kill -SEGV 1'; }

# wait_recorded <instance-id> <after game id> <timeout s>: until the instance's
# latest game is another one than <after game id> and FINISHED with 2 result rows
# (the record writer may still be recovering its connections after an outage).
# Prints the seconds it took, fails on timeout.
wait_recorded() {
  local start=$SECONDS g st=""
  while [ $((SECONDS - start)) -lt "$3" ]; do
    g=$(latest_game "$1" 2>/dev/null || true)
    if [ -n "$g" ] && [ "${g% *}" != "$2" ]; then
      st=$(db_status "${g% *}")
      if [ "$st" = "FINISHED snapshots=0 results=2" ]; then echo $((SECONDS - start)); return 0; fi
    fi
    sleep 2
  done
  echo "expected a new FINISHED game of $1 with 2 result rows within $3s, latest: [$g] $st" >&2
  return 1
}
