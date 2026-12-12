# shellcheck shell=bash
# SSH to the Stage 2 VMs as the deploy user, shared by deploy.sh and
# tests/security/host_audit.sh. Sourced, not run.
#
#   DEPLOY_SSH_KEY_FILE  private key of the environment's deploy key (in CI written
#                        from the environment secret DEPLOY_SSH_KEY to a 0600 file)
#   DEPLOY_KNOWN_HOSTS   known_hosts file with one line per VM, keyed by VM name
#                        ("app-staging ssh-ed25519 AAAA..."; in CI
#                        with_deploy_key.sh writes it from the environment
#                        variable SSH_KNOWN_HOSTS or the committed
#                        infra/known_hosts). Unset: infra/known_hosts. Host keys
#                        are always checked; an unknown or changed key stops the run.
#   DEPLOY_SSH_OPTS      extra ssh options (local tests: "-p 22202")
#   DEPLOY_HOST_<VM>     address override per VM (local tests: DEPLOY_HOST_APP_STAGING=127.0.0.1)
#   DEPLOY_CTL_DIR       directory of the control sockets (one master connection
#                        per VM, reused by every command of a run)
#
# The deploy key only works from ops (10.1.2.10) and only for commands
# (no-pty, no forwarding): the runner on ops is where these scripts run.

SSH_LIB_REPO="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"

# vm_address <vm>: the VM's internal address (or its DEPLOY_HOST_<VM> override).
vm_address() {
  local vm=$1 var
  var="DEPLOY_HOST_$(tr 'a-z-' 'A-Z_' <<<"$vm")"
  if [ -n "${!var:-}" ]; then echo "${!var}"; return; fi
  case $vm in
    ops) echo 10.1.2.10 ;;
    app-prod) echo 10.1.2.20 ;;
    db-prod) echo 10.1.2.21 ;;
    app-staging) echo 10.1.2.30 ;;
    *) echo "unknown VM $vm" >&2; return 1 ;;
  esac
}

# on_vm <vm> <command...>: runs the command (one string, interpreted by the
# remote shell) as deploy on the VM. stdin is passed through.
on_vm() {
  local vm=$1 addr
  shift
  addr=$(vm_address "$vm") || return
  : "${DEPLOY_SSH_KEY_FILE:?DEPLOY_SSH_KEY_FILE is not set}" "${DEPLOY_CTL_DIR:?DEPLOY_CTL_DIR is not set}"
  local known=${DEPLOY_KNOWN_HOSTS:-$SSH_LIB_REPO/infra/known_hosts}
  # shellcheck disable=SC2086 # DEPLOY_SSH_OPTS is a list of options
  ssh -i "$DEPLOY_SSH_KEY_FILE" -o IdentitiesOnly=yes -o BatchMode=yes \
    -o StrictHostKeyChecking=yes -o UserKnownHostsFile="$known" -o HostKeyAlias="$vm" \
    -o ControlMaster=auto -o ControlPath="$DEPLOY_CTL_DIR/%C" -o ControlPersist=600 \
    -o ConnectTimeout=10 -o ServerAliveInterval=15 -o ServerAliveCountMax=4 -o LogLevel=ERROR \
    ${DEPLOY_SSH_OPTS:-} "deploy@$addr" "$@"
}

# close_vm <vm>: ends the VM's master connection (if any).
close_vm() {
  local vm=$1 addr
  addr=$(vm_address "$vm") || return 0
  # shellcheck disable=SC2086
  ssh -o ControlPath="$DEPLOY_CTL_DIR/%C" -o HostKeyAlias="$vm" ${DEPLOY_SSH_OPTS:-} -O exit "deploy@$addr" >/dev/null 2>&1 || true
}
