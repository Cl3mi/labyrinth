#!/usr/bin/env bash
# host_steps.sh <step> [args]: the deploy steps that run on a Stage 2 VM, as the
# deploy user, in /home/deploy/labyrinth (where deploy.sh has unpacked deploy/ and
# written .env). deploy.sh calls them over SSH, one step per call:
#
#   pull <service>...           pull the images of these services (the game image
#                               first, so a missing digest stops the deploy early)
#   agents <service>...         monitoring agents (project agents)
#   db <env> [--exporter]       Postgres up (healthy), migration job, monitor
#                               password; --exporter: postgres-exporter (db-prod)
#   pause                       autoscaler pause file, then wait for a running pass
#   app <env> <min_free> <min_running> <max_instances> [--no-drain]
#                               Traefik, autoscaler files, stopped game containers
#                               recreated on the new image (not started), the
#                               minimum started, the running ones replaced by
#                               rollout.py (drain, or --no-drain)
#   ops                         Prometheus targets, Alertmanager webhook file, the
#                               ops stack
#   units <file>...             these unit files (paths below this directory) become
#                               the content of /opt/labyrinth/units, then
#                               `sudo team02-install-units` installs them
#
# .env holds COMPOSE_PROJECT_NAME and COMPOSE_FILE (absolute paths), so a plain
# `docker compose` here, and the autoscaler with --project-directory, address the
# host's stack. Secrets stay in .env (0600); nothing here prints them.
set -euo pipefail

DIR=/home/deploy/labyrinth
[ -n "${HOST_STEPS_DIR:-}" ] && DIR=$HOST_STEPS_DIR
cd "$DIR"
PAUSE=/etc/labyrinth/autoscaler.pause
log() { printf 'host %s: %s\n' "$(hostname)" "$*"; }
die() { printf 'host %s: ERROR: %s\n' "$(hostname)" "$*" >&2; exit 1; }

[ -f .env ] || die "$DIR/.env missing"
chmod 0600 .env

# env_value <KEY>: a value from .env (single-quoted lines as render_env.py writes them)
env_value() {
  local line
  line=$(grep -m1 "^$1=" .env) || die "$1 missing in .env"
  line=${line#*=}
  line=${line#\'}
  printf '%s' "${line%\'}"
}

agents_compose() { docker compose -p agents --env-file .env -f agents/compose.yml "$@"; }

step_pull() {
  docker compose pull --quiet "$@"
}

step_agents() {
  agents_compose up -d --quiet-pull --wait --wait-timeout 180 "$@"
  log "agents up: $*"
}

step_db() {
  local env=$1 exporter=${2:-}
  # the backup units read db/.env
  install -m 0600 .env db/.env
  docker compose up -d --quiet-pull --wait --wait-timeout 300 postgres
  DB_ENV_FILE=$DIR/.env db/migrate.sh "$env"
  DB_ENV_FILE=$DIR/.env db/set_monitor_password.sh "$env"
  if [ "$exporter" = --exporter ]; then
    docker compose up -d --quiet-pull --wait --wait-timeout 120 postgres-exporter
  fi
  log "database up and migrated ($env)"
}

step_pause() {
  : >"$PAUSE"
  # a pass that started before the pause file existed may still be acting
  local t=0
  while [ "$(systemctl is-active labyrinth-autoscaler.service 2>/dev/null || true)" = activating ] && [ $t -lt 120 ]; do
    sleep 2
    t=$((t + 2))
  done
  log "autoscaler paused"
}

step_app() {
  local env=$1 min_free=$2 min_running=$3 max=$4 no_drain=${5:-}
  local count prefix host base vm_ip lobby n running started=0
  [ -f "$PAUSE" ] || die "autoscaler not paused (step pause first)"
  count=$(env_value INSTANCE_COUNT)
  prefix=$(env_value SERVER_NAME_PREFIX)
  host=$(env_value SERVER_PUBLICHOST)
  base=$(env_value GAME_PORT_1)
  vm_ip=$(env_value VM_IP)
  lobby="$(env_value MANAGEMENT_API_URL)/servers"

  docker compose up -d --quiet-pull --wait --wait-timeout 120 traefik

  # autoscaler: code (lobby.py next to it, Python finds it in the script's
  # directory) and its configuration; the units come with the units step
  install -m 0644 app/autoscaler/autoscaler.py lib/lobby.py /opt/labyrinth/autoscaler/
  local tmp=/etc/labyrinth/autoscaler.env.tmp
  cat >"$tmp" <<EOF
# written by the deploy (deploy/scripts/host_steps.sh); nothing secret
AUTOSCALER_ENV="$env"
MIN_FREE="$min_free"
MIN_RUNNING="$min_running"
MAX_INSTANCES="$max"
IDLE_BEFORE_STOP="300"
UNHEALTHY_BEFORE_RESTART="30"
NAME_PREFIX="$prefix #"
PUBLIC_HOST="$host"
BASE_PORT="$base"
VM_IP="$vm_ip"
LOBBY_URL="$lobby"
COMPOSE_PROJECT="app"
COMPOSE_DIR="$DIR"
EOF
  chmod 0644 "$tmp"
  mv "$tmp" /etc/labyrinth/autoscaler.env

  # stopped (or never created) game containers 1..count: recreated on the new
  # image, not started, so every container of this host is on the deployed digest
  running=" $(docker compose ps --status running --format '{{.Service}}' | tr '\n' ' ') "
  for n in $(seq 1 "$count"); do
    case $running in *" game-$n "*) continue ;; esac
    docker compose up -d --no-start --no-deps --quiet-pull "game-$n"
  done
  # first deploy (or fewer running than the minimum): start the lowest ones now
  local nrun
  nrun=$(grep -o ' game-[0-9]* ' <<<"$running" | wc -l || true)
  for n in $(seq 1 "$count"); do
    [ $((nrun + started)) -lt "$min_running" ] || break
    case $running in *" game-$n "*) continue ;; esac
    docker compose up -d --no-deps --wait --wait-timeout 180 "game-$n"
    started=$((started + 1))
    log "started game-$n (minimum $min_running running)"
  done

  COMPOSE_PROJECT=app COMPOSE_DIR=$DIR python3 scripts/rollout.py --env-file .env ${no_drain:+"$no_drain"}
}

step_ops() {
  python3 scripts/render_targets.py /srv/data/prometheus-targets prod staging
  (
    set -a
    # shellcheck disable=SC1091
    . ./.env
    set +a
    ops/render_webhook_url.sh /srv/data/alertmanager-secret/webhook_url
  )
  docker compose up -d --quiet-pull --wait --wait-timeout 300
  log "ops stack up"
}

step_units() {
  local f
  for f in "$@"; do [ -f "$f" ] || die "unit file $f missing"; done
  find /opt/labyrinth/units -mindepth 1 -maxdepth 1 -delete
  for f in "$@"; do install -m 0644 "$f" /opt/labyrinth/units/; done
  sudo -n /usr/local/sbin/team02-install-units
}

step=${1:?usage: host_steps.sh <pull|agents|db|pause|app|ops|units> [args]}
shift
case $step in
  pull) step_pull "$@" ;;
  agents) step_agents "$@" ;;
  db) step_db "$@" ;;
  pause) step_pause ;;
  app) step_app "$@" ;;
  ops) step_ops ;;
  units) step_units "$@" ;;
  *) die "unknown step $step" ;;
esac
