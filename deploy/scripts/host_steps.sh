#!/usr/bin/env bash
# host_steps.sh <step> [args]: the deploy steps that run on a Stage 2 VM, as the
# deploy user, in /home/deploy/labyrinth (where deploy.sh has unpacked deploy/ and
# uploaded the new env file as .env.new). deploy.sh calls them over SSH, one step
# per call:
#
#   activate [--ghcr-login <user>] <agent>...
#                               pull every image the new env file names (the stack
#                               of this VM and these agents) with .env.new, and only
#                               when all pulls succeeded make it .env; on a failed
#                               pull .env.new is removed and the running .env, and
#                               with it the autoscaler, stay as they were.
#                               --ghcr-login: the game image is private; first
#                               `docker login ghcr.io` as <user> with the token read
#                               from stdin (never an argument or a file of ours),
#                               and `docker logout ghcr.io` right after the pulls,
#                               also when they or the login fail
#   agents <service>...         monitoring agents (project agents); Alloy is
#                               restarted when its configuration file changed
#   db <env> [--exporter]       Postgres up (healthy), configuration reloaded (a
#                               changed pg_hba.conf applies; a broken one fails the
#                               step), migration job, monitor password;
#                               --exporter: postgres-exporter (db-prod)
#   pause                       autoscaler pause file, then wait (at most 120 s,
#                               else fail) for a pass that was already running
#   app <env> <min_free> <min_running> <max_instances> [--no-drain]
#                               Traefik, autoscaler files, stopped game containers
#                               recreated on the new image (not started), the
#                               minimum started, the running ones replaced by
#                               rollout.py (drain, or --no-drain). A drain deploy
#                               refuses to recreate Traefik (changed image or
#                               configuration) while a game runs: that would cut
#                               every game's connection at once; such a change
#                               needs --no-drain (a maintenance window)
#   ops                         Prometheus targets, Alertmanager webhook file, the
#                               ops stack; then Prometheus, Alertmanager and the
#                               blackbox exporter re-read their configuration
#                               (SIGHUP), Loki is restarted when its configuration
#                               file changed
#   units <file>...             these unit files (paths below this directory) become
#                               the content of /opt/labyrinth/units, then
#                               `sudo team02-install-units` installs them
#
# .env holds COMPOSE_PROJECT_NAME and COMPOSE_FILE (absolute paths), so a plain
# `docker compose` here, and the autoscaler with --project-directory, address the
# host's stack. Secrets stay in .env (0600); nothing here prints them.
set -euo pipefail

DIR=${HOST_STEPS_DIR:-/home/deploy/labyrinth}
ETC=${HOST_STEPS_ETC:-/etc/labyrinth}
PAUSE=${HOST_STEPS_PAUSE:-$ETC/autoscaler.pause}
PAUSE_WAIT=${HOST_STEPS_PAUSE_WAIT:-120}
log() { printf 'host %s: %s\n' "$(hostname)" "$*"; }
die() { printf 'host %s: ERROR: %s\n' "$(hostname)" "$*" >&2; exit 1; }

# env_value <KEY>: a value from .env (single-quoted lines as render_env.py writes them)
env_value() {
  local line
  line=$(grep -m1 "^$1=" .env) || die "$1 missing in .env"
  line=${line#*=}
  line=${line#\'}
  printf '%s' "${line%\'}"
}

agents_compose() { docker compose -p agents --env-file .env -f agents/compose.yml "$@"; }

# Compose recreates a container when its compose definition changes, not when only
# a bind-mounted configuration file changed (the deploy overwrites those in place).
# Services that read such a file only at start are restarted when its hash differs
# from the one the last deploy recorded in .state/ (or none is recorded yet: a
# container from before the record existed may still run an older file).
file_sum() { sha256sum "$1" | cut -d' ' -f1; }
changed_since_deploy() { [ "$(cat ".state/$1.sha256" 2>/dev/null || true)" != "$(file_sum "$2")" ]; }
record_deployed() { mkdir -p .state; file_sum "$2" >".state/$1.sha256"; }

# the registry credentials docker login stored for deploy are removed again
ghcr_logout() { docker logout ghcr.io >/dev/null 2>&1 || log "WARNING: docker logout ghcr.io failed"; }

step_activate() {
  local login_user=""
  if [ "${1:-}" = --ghcr-login ]; then
    login_user=${2:-}
    [ -n "$login_user" ] || die "--ghcr-login needs a user name"
    shift 2
  fi
  [ -f .env.new ] || die "$DIR/.env.new missing"
  chmod 0600 .env.new
  if [ -n "$login_user" ]; then
    # logout on every way out of this step: failure, interrupt, lost connection
    trap ghcr_logout EXIT
    trap 'exit 129' HUP
    trap 'exit 130' INT
    trap 'exit 143' TERM
    if ! docker login ghcr.io -u "$login_user" --password-stdin >/dev/null; then
      rm -f .env.new
      die "docker login ghcr.io failed: the new env file was discarded, .env is unchanged"
    fi
  fi
  # no agents named: nothing to pull for them (not a failure)
  if ! docker compose --env-file .env.new pull --quiet \
     || { [ $# -gt 0 ] && ! docker compose -p agents --env-file .env.new -f agents/compose.yml pull --quiet "$@"; }; then
    rm -f .env.new
    die "pull failed: the new env file was discarded, .env is unchanged"
  fi
  if [ -n "$login_user" ]; then
    ghcr_logout
    trap - EXIT HUP INT TERM
  fi
  mv .env.new .env
  log "images pulled, new env file active"
}

# running_count <running list>: how many game-N services the list names
# (0 when none: grep finding nothing is not an error here)
running_count() { { grep -o 'game-[0-9]*' <<<"$1" || true; } | wc -l; }

# traefik_changed: yes if a Traefik container exists whose configuration hash
# differs from what `up` would create now (image or configuration changed), else no
traefik_changed() {
  local id have want
  id=$(docker compose ps -aq traefik)
  [ -n "$id" ] || { echo no; return; }
  have=$(docker inspect -f '{{index .Config.Labels "com.docker.compose.config-hash"}}' "$id")
  want=$(docker compose config --hash traefik | awk '{print $2}')
  [ "$have" = "$want" ] && echo no || echo yes
}

step_agents() {
  agents_compose up -d --quiet-pull --wait --wait-timeout 180 "$@"
  case " $* " in
  *" alloy "*)
    if changed_since_deploy alloy-config agents/alloy/config.alloy; then
      agents_compose restart alloy
      # back to healthy before the next step (the host audit checks its listener)
      agents_compose up -d --no-deps --wait --wait-timeout 180 alloy
      log "Alloy restarted (configuration changed)"
    fi
    record_deployed alloy-config agents/alloy/config.alloy
    ;;
  esac
  log "agents up: $*"
}

step_db() {
  local env=$1 exporter=${2:-}
  # the backup units read db/.env
  install -m 0600 .env db/.env
  docker compose up -d --quiet-pull --wait --wait-timeout 300 postgres
  # pg_hba.conf is bind-mounted: re-read it (and postgresql.conf) on every deploy.
  # The superuser over the container's socket: only it may call pg_reload_conf().
  # Postgres keeps the old rules when the new file has an error, so check for that.
  local hba_errors
  hba_errors=$(docker compose exec -T postgres psql -X -qtA -v ON_ERROR_STOP=1 -U postgres -d postgres \
    -c 'SELECT pg_reload_conf()' -c 'SELECT count(*) FROM pg_hba_file_rules WHERE error IS NOT NULL') \
    || die "Postgres configuration reload failed"
  [ "${hba_errors##*$'\n'}" = 0 ] || die "pg_hba.conf has errors; Postgres keeps the previous rules"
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
  while [ "$(systemctl is-active labyrinth-autoscaler.service 2>/dev/null || true)" = activating ]; do
    [ "$t" -lt "$PAUSE_WAIT" ] || die "an autoscaler pass is still running after ${PAUSE_WAIT} s"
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

  running=" $(docker compose ps --status running --format '{{.Service}}' | tr '\n' ' ') "
  if [ -z "$no_drain" ] && [ "$(running_count "$running")" -gt 0 ] && [ "$(traefik_changed)" = yes ]; then
    die "Traefik would be recreated (image or configuration changed), which cuts every running game; deploy with --no-drain in a maintenance window"
  fi
  docker compose up -d --quiet-pull --wait --wait-timeout 120 traefik

  # autoscaler: code (lobby.py next to it, Python finds it in the script's
  # directory) and its configuration; the units come with the units step
  install -m 0644 app/autoscaler/autoscaler.py lib/lobby.py /opt/labyrinth/autoscaler/
  local tmp=$ETC/autoscaler.env.tmp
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
  mv "$tmp" "$ETC/autoscaler.env"

  # stopped (or never created) game containers 1..count: recreated on the new
  # image, not started, so every container of this host is on the deployed digest
  for n in $(seq 1 "$count"); do
    case $running in *" game-$n "*) continue ;; esac
    docker compose up -d --no-start --no-deps --quiet-pull "game-$n"
  done
  # first deploy (or fewer running than the minimum): start the lowest ones now
  local nrun
  nrun=$(running_count "$running")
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
  # bind-mounted configuration files keep their inode (the deploy overwrites them
  # in place), but these services read them only at start or on SIGHUP
  docker compose kill -s HUP prometheus alertmanager blackbox
  # Loki has no reload signal
  if changed_since_deploy loki-config ops/loki/config.yml; then
    docker compose restart loki
    # back to healthy before the host audit, which checks its listener
    docker compose up -d --no-deps --wait --wait-timeout 180 loki
    log "Loki restarted (configuration changed)"
  fi
  record_deployed loki-config ops/loki/config.yml
  log "ops stack up, Prometheus, Alertmanager and blackbox reloaded"
}

step_units() {
  local f
  for f in "$@"; do [ -f "$f" ] || die "unit file $f missing"; done
  find /opt/labyrinth/units -mindepth 1 -maxdepth 1 -delete
  for f in "$@"; do install -m 0644 "$f" /opt/labyrinth/units/; done
  sudo -n /usr/local/sbin/team02-install-units
}

main() {
  local step=${1:?usage: host_steps.sh <activate|agents|db|pause|app|ops|units> [args]}
  shift
  cd "$DIR"
  if [ "$step" != activate ]; then
    [ -f .env ] || die "$DIR/.env missing"
    chmod 0600 .env
  fi
  case $step in
  activate) step_activate "$@" ;;
  agents) step_agents "$@" ;;
  db) step_db "$@" ;;
  pause) step_pause ;;
  app) step_app "$@" ;;
  ops) step_ops ;;
  units) step_units "$@" ;;
  *) die "unknown step $step" ;;
  esac
}

# sourced by test_host_steps.sh: functions only
if [ "${BASH_SOURCE[0]}" = "$0" ]; then main "$@"; fi
