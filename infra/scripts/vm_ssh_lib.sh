# shellcheck shell=bash
# SSH from a team laptop (on the VPN) to the Stage 2 VMs as a team user, through
# the bastion: ops answers on the Stage 2 public IP, port 22; every other VM is
# reached from there (ssh -W through ops, like ssh -J). Shared by team_users.sh
# and collect_host_keys.sh. Sourced, not run.
#
#   VM_SSH_USER         your team user name on the VMs (infra/team-keys/<user>.pub);
#                       default: $USER
#   VM_SSH_KNOWN_HOSTS  host keys keyed by VM name ("<vm> <type> <key>"); default
#                       infra/known_hosts. A VM with an entry there is checked
#                       against it strictly (HostKeyAlias=<vm>); a VM without one
#                       falls back to your own ~/.ssh/known_hosts, where ssh asks
#                       on the first connection.
# Test hooks (the boot tests point them at a local VM):
#   VM_SSH_HOST   address used for every VM instead of the real ones (no bastion
#                 unless VM_SSH_JUMP is set)
#   VM_SSH_PORT   SSH port of the target (default 22)
#   VM_SSH_JUMP   bastion as user@host[:port] instead of <user>@<public IP>:22;
#                 "none": connect directly
#   VM_SSH_OPTS   extra ssh options, placed first (ssh keeps the first value of an
#                 option, so they win over the ones set here)
#   DEPLOY_ENVS_DIR  replaces deploy/envs (the public IP), as for deploy.sh

VM_SSH_REPO="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
VM_NAMES=(ops app-staging db-prod app-prod)

vm_ssh_user() { echo "${VM_SSH_USER:-${USER:?USER is not set}}"; }
vm_known_hosts() { echo "${VM_SSH_KNOWN_HOSTS:-$VM_SSH_REPO/infra/known_hosts}"; }

# vm_valid <name>: one of the four Stage 2 VMs
vm_valid() { case " ${VM_NAMES[*]} " in *" $1 "*) return 0 ;; *) return 1 ;; esac; }

# vm_ip <vm>: the VM's fixed internal address from infra/locals.tf
vm_ip() {
  local ip
  ip=$(awk -v vm="\"$1\"" '
    $1 == vm && $2 == "=" && $3 == "{" { inside = 1; next }
    inside && $1 == "ip" { gsub(/"/, "", $3); print $3; exit }
    inside && $1 == "}" { inside = 0 }' "$VM_SSH_REPO/infra/locals.tf")
  [[ $ip =~ ^[0-9]+\.[0-9]+\.[0-9]+\.[0-9]+$ ]] || { echo "no address for VM $1 in infra/locals.tf" >&2; return 1; }
  echo "$ip"
}

# vm_public_ip: the Stage 2 public IP (deploy/envs/staging.json public_ip, set
# from `tofu output public_ip` after the first apply)
vm_public_ip() {
  local ip
  ip=$(python3 -c 'import json, sys; print(json.load(open(sys.argv[1])).get("public_ip", ""))' \
    "${DEPLOY_ENVS_DIR:-$VM_SSH_REPO/deploy/envs}/staging.json")
  [[ $ip =~ ^[0-9]+\.[0-9]+\.[0-9]+\.[0-9]+$ ]] \
    || { echo "public_ip in deploy/envs/staging.json is not set ('$ip'): fill it from 'tofu output public_ip'" >&2; return 1; }
  echo "$ip"
}

# vm_has_host_key <vm> [file]: the known hosts file has an entry for the VM
vm_has_host_key() { grep -q "^$1 " "${2:-$(vm_known_hosts)}" 2>/dev/null; }

# _vm_key_opts <vm>: host key options for the VM (see VM_SSH_KNOWN_HOSTS)
_vm_key_opts() {
  local kh
  kh=$(vm_known_hosts)
  if vm_has_host_key "$1" "$kh"; then
    printf '%s\n' -o "HostKeyAlias=$1" -o "UserKnownHostsFile=$kh" -o StrictHostKeyChecking=yes
  else
    echo "vm_ssh: no host key for $1 in ${kh#"$VM_SSH_REPO"/}: ssh checks it against your ~/.ssh/known_hosts (verify a new one against the console, infra/README.md)" >&2
  fi
}

# vm_target <vm>: "<address> <port> <jump>" (jump: user@host:port or none)
vm_target() {
  local vm=$1 user pub
  user=$(vm_ssh_user)
  if [ -n "${VM_SSH_HOST:-}" ]; then
    echo "$VM_SSH_HOST ${VM_SSH_PORT:-22} ${VM_SSH_JUMP:-none}"
    return
  fi
  pub=$(vm_public_ip) || return
  if [ "$vm" = ops ]; then
    echo "$pub ${VM_SSH_PORT:-22} ${VM_SSH_JUMP:-none}"
  else
    echo "$(vm_ip "$vm") ${VM_SSH_PORT:-22} ${VM_SSH_JUMP:-$user@$pub:22}"
  fi
}

# _vm_quote <words...>: shell-quoted, each followed by a space (nothing for none)
_vm_quote() { [ $# -eq 0 ] || printf '%q ' "$@"; }

# vm_ssh <vm> <remote command...>: one SSH connection to the VM as the team user
# (stdin passed through)
vm_ssh() {
  local vm=$1 addr port jump user extra=() keyopts=() cmd
  shift
  user=$(vm_ssh_user)
  read -r addr port jump <<<"$(vm_target "$vm")" || return
  [ -n "$addr" ] || return 1
  # shellcheck disable=SC2206 # VM_SSH_OPTS is a list of options
  extra=(${VM_SSH_OPTS:-})
  mapfile -t keyopts < <(_vm_key_opts "$vm")
  cmd=(ssh "${extra[@]}" "${keyopts[@]}")
  if [ "$jump" != none ]; then
    local jkey=() jhost=${jump%:*} jport=22
    [[ $jump != *:* ]] || jport=${jump##*:}
    mapfile -t jkey < <(_vm_key_opts ops)
    # the bastion hop is its own ssh process (ProxyJump would not pass it the
    # options above): same options, the bastion's host key, then -W to the VM
    cmd+=(-o "ProxyCommand=ssh $(_vm_quote "${extra[@]}" "${jkey[@]}")-o ConnectTimeout=15 -p $jport -W %h:%p $jhost")
  fi
  cmd+=(-o ConnectTimeout=15 -o ServerAliveInterval=15 -p "$port" "$user@$addr" "$@")
  "${cmd[@]}"
}
