#!/usr/bin/env bash
# deploy.sh <staging|prod> <sha256:digest> [--no-drain] [--dry-run]
# deploy.sh ops [--dry-run]
#
# Deploys one environment from the runner on ops, over SSH as the deploy user
# (deploy/scripts/ssh_lib.sh: key, known hosts, one master connection per VM).
# The game image is always the digest given, never a tag.
#
#   staging  app-staging: agents, Postgres + migration job, Traefik, game-1
#   prod     db-prod first (agents, Postgres + migration job, postgres-exporter),
#            then app-prod (agents, Traefik, game-1..10)
#   ops      the ops stack and its agents
#
# Per VM:
#   1. render the VM's env file locally (render_env.py, umask 077; the secrets
#      come from the environment: the GitHub environment's secrets);
#   2. copy deploy/ and the server's migrations to /home/deploy/labyrinth (files
#      overwritten in place, so bind-mounted configs keep their inode) and the
#      env file to .env.new (0600), which becomes .env only after every image it
#      names was pulled (a failed pull leaves the running .env untouched);
#   3. agents up -> db up -> migration job -> Traefik (host_steps.sh);
#   4. app VMs: autoscaler paused, stopped game containers recreated on the new
#      image without starting them (`up -d --no-start --no-deps`);
#   5. running ones replaced by rollout.py (drain: idle ones first, a busy one
#      after 600 s; --no-drain: two at a time without waiting);
#   6. systemd units (autoscaler; backup and prune where the database runs, once
#      deploy/db/backup/age.pub is committed; prod refuses to deploy without it)
#      through team02-install-units;
#   7. tests/security/host_audit.sh per VM: any deviation fails the deploy.
# A trap removes the autoscaler pause file, the local rendered files and the
# master connections, also on failure or interrupt.
#
# Private game image: with GHCR_TOKEN set (the job's GITHUB_TOKEN, packages:
# read) and GHCR_USER (github.actor), the activate step logs in to ghcr.io on the
# VM before its pulls and logs out right after them, also when they fail. The
# token travels on the step's stdin over SSH: never in a command line, an env
# file or the log. Without GHCR_TOKEN the image is pulled anonymously (public).
#
# --dry-run renders the env files (so a missing secret or an unset public IP
# fails here as well) and prints every remote step instead of running it.
# DEPLOY_ENVS_DIR (local tests only) replaces deploy/envs.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
# shellcheck source-path=SCRIPTDIR source=ssh_lib.sh
source "$HERE/ssh_lib.sh"

REMOTE_DIR=/home/deploy/labyrinth

usage() { sed -n '2,3p' "$0" | sed 's/^# //' >&2; exit 2; }

env="" digest="" no_drain="" dry=0
while [ $# -gt 0 ]; do
  case $1 in
    --no-drain) no_drain=--no-drain ;;
    --dry-run) dry=1 ;;
    staging|prod|ops) [ -z "$env" ] || usage; env=$1 ;;
    -*) usage ;;
    *) if [ -n "$env" ] && [ -z "$digest" ]; then digest=$1; else usage; fi ;;
  esac
  shift
done
[ -n "$env" ] || usage
if [ "$env" = ops ]; then
  if [ -n "$digest" ] || [ -n "$no_drain" ]; then usage; fi
else
  [[ $digest =~ ^sha256:[0-9a-f]{64}$ ]] || { echo "deploy: digest must be sha256:<64 hex>, got '$digest'" >&2; exit 2; }
fi

# the registry token stays in this shell only (not exported to any child process)
ghcr_token=${GHCR_TOKEN:-}
ghcr_user=${GHCR_USER:-}
unset GHCR_TOKEN
if [ -n "$ghcr_token" ] && ! [[ $ghcr_user =~ ^[A-Za-z0-9][A-Za-z0-9-]{0,38}(\[bot\])?$ ]]; then
  echo "deploy: GHCR_TOKEN is set, but GHCR_USER is not a GitHub user name: '$ghcr_user'" >&2
  exit 2
fi

case $env in
  staging) vms=(app-staging) ;;
  prod) vms=(db-prod app-prod) ;;
  ops) vms=(ops) ;;
esac

log() { printf 'deploy %s: %s\n' "$env" "$*"; }

umask 077
work=$(mktemp -d)
export DEPLOY_CTL_DIR=${DEPLOY_CTL_DIR:-$work/ctl}
mkdir -p "$DEPLOY_CTL_DIR"
paused=()

# remote <vm> <command>: runs (or with --dry-run prints) a command on the VM
remote() {
  local vm=$1
  shift
  if [ "$dry" = 1 ]; then
    printf '[%s] %s\n' "$vm" "$*"
  else
    on_vm "$vm" "$@"
  fi
}

cleanup() {
  local rc=$? vm
  trap - EXIT INT TERM
  for vm in "${paused[@]}"; do
    remote "$vm" "rm -f /etc/labyrinth/autoscaler.pause" \
      || echo "deploy: WARNING: could not remove the autoscaler pause file on $vm" >&2
  done
  if [ "$dry" = 0 ]; then
    for vm in "${vms[@]}"; do close_vm "$vm"; done
  fi
  rm -rf "$work"
  [ "$rc" -eq 0 ] || log "FAILED (exit $rc)"
  exit "$rc"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

# env_flag <env> <key>: "true" if deploy/envs/<env>.json sets the key to true
env_flag() {
  python3 - "${DEPLOY_ENVS_DIR:-$REPO/deploy/envs}/$1.json" "$2" <<'PY'
import json, sys
print("true" if json.load(open(sys.argv[1])).get(sys.argv[2]) is True else "false")
PY
}

# Per VM: env (render_env.py), roles, --vm, compose project and files, agents.
vm_config() {
  local vm=$1
  case $vm in
    app-staging) R_ENV=staging R_ROLES=app,db,agents R_VM=app PROJECT=app
      FILES="app/compose.yml db/compose.yml db/compose.staging.yml" ;;
    app-prod) R_ENV=prod R_ROLES=app,agents R_VM=app PROJECT=app FILES="app/compose.yml" ;;
    db-prod) R_ENV=prod R_ROLES=db,agents R_VM=db PROJECT=db FILES="db/compose.yml" ;;
    ops) R_ENV=ops R_ROLES=ops,agents R_VM=ops PROJECT=ops FILES="ops/compose.yml" ;;
  esac
  AGENTS="node-exporter"
  case $vm in
    ops) AGENTS="node-exporter cadvisor alloy" ;;
    db-prod) [ "$(env_flag prod alloy)" = true ] && AGENTS="$AGENTS alloy" ;;
    app-*)
      [ "$(env_flag "$R_ENV" cadvisor)" = true ] && AGENTS="$AGENTS cadvisor"
      [ "$(env_flag "$R_ENV" alloy)" = true ] && AGENTS="$AGENTS alloy" ;;
  esac
  return 0
}

# 1. env file of the VM (stays in $work, removed by the trap)
render_vm_env() {
  local vm=$1 f list=""
  local out="$work/$vm.env"
  vm_config "$vm"
  python3 "$REPO/deploy/scripts/render_env.py" "$R_ENV" "$R_ROLES" --vm "$R_VM" \
    ${digest:+--digest "$digest"} >"$out"
  for f in $FILES; do list="${list:+$list:}$REMOTE_DIR/$f"; done
  printf "%s='%s'\n" COMPOSE_PROJECT_NAME "$PROJECT" COMPOSE_FILE "$list" >>"$out"
  chmod 0600 "$out"
}

# 2. deploy/ (without the laptop overrides) plus the migrations, as one tar
# Readable for the containers' users (Postgres reads db/init and pg_hba.conf as
# uid 70, Traefik its dynamic.yml as 65534): directories 0755, files 0644 or 0755,
# whatever this run's umask is. Nothing in it is secret.
make_bundle() {
  local b="$work/bundle"
  mkdir -p "$b"
  tar -C "$REPO/deploy" --exclude=__pycache__ --exclude=./local -cf - . | tar -C "$b" -xf -
  rm -rf "$b/db/migrations"
  mkdir -p "$b/db/migrations"
  cp "$REPO"/Labyrinth.Server/src/main/resources/db/migration/V*__*.sql "$b/db/migrations/"
  chmod -R u=rwX,go=rX "$b"
  tar -C "$b" --owner=0 --group=0 -cf "$work/bundle.tar" .
}

copy_to() {
  local vm=$1
  if [ "$dry" = 1 ]; then
    printf '[%s] copy deploy/ + migrations to %s, %s.env to %s/.env.new (0600)\n' "$vm" "$REMOTE_DIR" "$vm" "$REMOTE_DIR"
    return
  fi
  on_vm "$vm" "set -e; mkdir -p $REMOTE_DIR; rm -rf $REMOTE_DIR/db/migrations; tar --overwrite --no-same-owner -xpf - -C $REMOTE_DIR" \
    <"$work/bundle.tar"
  # .env.new becomes .env only after every image it names was pulled (activate)
  on_vm "$vm" "set -e; umask 077; cat >$REMOTE_DIR/.env.new; chmod 0600 $REMOTE_DIR/.env.new" \
    <"$work/$vm.env"
}

steps() { local vm=$1; shift; remote "$vm" "$REMOTE_DIR/scripts/host_steps.sh $*"; }

# activate <vm> <agent>...: the pulls, with a registry login when GHCR_TOKEN is set
# (the token on stdin; printf is a shell builtin, so it is in no process's argv)
activate() {
  local vm=$1
  shift
  if [ -z "$ghcr_token" ]; then
    steps "$vm" activate "$@"
    return
  fi
  local cmd="$REMOTE_DIR/scripts/host_steps.sh activate --ghcr-login '$ghcr_user' $*"
  if [ "$dry" = 1 ]; then
    printf '[%s] %s (token on stdin)\n' "$vm" "$cmd"
  else
    printf '%s\n' "$ghcr_token" | on_vm "$vm" "$cmd"
  fi
}

# units of a VM: the autoscaler on app VMs, backup and prune where the database
# runs. Without deploy/db/backup/age.pub there is no backup: prod refuses to deploy
# (checked before any VM is touched), staging deploys with a warning.
units_for() {
  local vm=$1 u=()
  case $vm in app-*) u+=(app/autoscaler/labyrinth-autoscaler.service app/autoscaler/labyrinth-autoscaler.timer) ;; esac
  case $vm in
    app-staging|db-prod)
      if [ -f "$REPO/deploy/db/backup/age.pub" ]; then
        u+=(db/backup/labyrinth-backup.service db/backup/labyrinth-backup.timer
            db/backup/labyrinth-prune.service db/backup/labyrinth-prune.timer)
      else
        echo "deploy: WARNING: deploy/db/backup/age.pub is not committed: no backup units on $vm" >&2
      fi ;;
  esac
  echo "${u[*]}"
}

audit() {
  local vm=$1
  if [ "$dry" = 1 ]; then
    printf '[%s] tests/security/host_audit.sh %s\n' "$vm" "$vm"
    return
  fi
  local image=""
  # the image the rendered env file names (D-03: every game container on it)
  case $vm in app-*) image=$(sed -n "s/^IMAGE='\(.*\)'$/\1/p" "$work/$vm.env") ;; esac
  HOST_AUDIT_IMAGE=$image "$REPO/tests/security/host_audit.sh" "$vm"
}

if [ "$env" = prod ] && [ ! -f "$REPO/deploy/db/backup/age.pub" ]; then
  echo "deploy: deploy/db/backup/age.pub is not committed: prod is never deployed without encrypted backups" >&2
  exit 1
fi
# an age.pub without a recipient would only show at the first nightly backup;
# accepted: the bare recipient (age-keygen -y) or age-keygen's "# public key:" line
if [ "$env" = prod ] && ! grep -Eq '^(# public key: )?age1[02-9ac-hj-np-z]{58}$' "$REPO/deploy/db/backup/age.pub"; then
  echo "deploy: deploy/db/backup/age.pub has no age public key line (age1 followed by 58 characters): prod is never deployed without encrypted backups" >&2
  exit 1
fi
for vm in "${vms[@]}"; do render_vm_env "$vm"; done
make_bundle
log "env files rendered for ${vms[*]}; image ${digest:-(none)}"

for vm in "${vms[@]}"; do
  vm_config "$vm"
  log "== $vm"
  copy_to "$vm"
  # shellcheck disable=SC2086 # AGENTS is a list of services
  activate "$vm" $AGENTS
  # shellcheck disable=SC2086
  steps "$vm" agents $AGENTS
  case $vm in
    app-staging) steps "$vm" db staging ;;
    db-prod) steps "$vm" db prod --exporter ;;
  esac
  case $vm in
    app-*)
      paused+=("$vm")
      steps "$vm" pause
      if [ "$vm" = app-prod ]; then
        steps "$vm" app prod 2 2 10 $no_drain
      else
        steps "$vm" app staging 1 1 1 $no_drain
      fi ;;
    ops) steps "$vm" ops ;;
  esac
  units=$(units_for "$vm")
  # shellcheck disable=SC2086 # a list of paths
  [ -z "$units" ] || steps "$vm" units $units
  audit "$vm"
  log "$vm done"
done
log "done"
