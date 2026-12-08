#!/usr/bin/env bash
# infra/scripts/collect_host_keys.sh [--ops-fingerprint SHA256:...] [<vm>...]
#
# Rewrites infra/known_hosts with the SSH host keys (ed25519) of the Stage 2 VMs
# (default: all four). Run it from a laptop on the VPN as a team user after an
# apply that created or rebuilt a VM (a rebuilt VM has new host keys), then
# commit the file: the deploy and team_users.sh check every connection against it.
#
# Trust starts at ops, the bastion:
#   - infra/known_hosts already has ops (and ops was not rebuilt): that entry is
#     used;
#   - otherwise ops's key is read with ssh-keyscan and its fingerprint must match
#     the one on the ops console: open the VM console in the CloudStack UI
#     (Compute -> Instances -> team02-ops -> View console) and read the ED25519
#     line above the login prompt ("256 SHA256:... root@team02-ops (ED25519)",
#     written at first boot to /etc/issue.d/team02-hostkey.issue; press Enter if
#     the prompt was drawn before it). Give the SHA256:... value with
#     --ops-fingerprint, or confirm it when asked. Never accept a key you have not
#     compared.
# Then one connection to ops (checked against that key) reads ops's own key from
# /etc/ssh/ssh_host_ed25519_key.pub and the other VMs' keys with ssh-keyscan
# from ops over the internal network. A VM that does not answer (not created yet)
# keeps its old line, if any.
#
#   VM_SSH_USER, VM_SSH_KNOWN_HOSTS (the file rewritten) and the test hooks: see
#   vm_ssh_lib.sh
# shellcheck source-path=SCRIPTDIR
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
source "$HERE/vm_ssh_lib.sh"

usage() { sed -n '2p' "$0" | sed 's/^# //' >&2; exit 2; }
die() { echo "collect_host_keys: $*" >&2; exit 1; }

want_fp="" vms=()
while [ $# -gt 0 ]; do
  case $1 in
    --ops-fingerprint) want_fp=${2:?}; shift ;;
    -*) usage ;;
    *) vm_valid "$1" || die "unknown VM '$1' (ops, app-staging, db-prod, app-prod)"; vms+=("$1") ;;
  esac
  shift
done
[ ${#vms[@]} -gt 0 ] || vms=("${VM_NAMES[@]}")

kh=$(vm_known_hosts)
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

# the ops key the connection is checked against
if vm_has_host_key ops "$kh"; then
  grep "^ops " "$kh" >"$tmp/trusted"
  echo "collect_host_keys: ops checked against its entry in ${kh#"$VM_SSH_REPO"/}"
else
  read -r addr port _ <<<"$(vm_target ops)"
  [ -n "$addr" ] || exit 1
  scan=$(ssh-keyscan -T 15 -t ed25519 -p "$port" "$addr" 2>/dev/null | grep -v '^#' | head -1 || true)
  [ -n "$scan" ] || die "no ed25519 host key from ops at $addr:$port"
  echo "ops ${scan#* }" >"$tmp/trusted"
  fp=$(ssh-keygen -l -f "$tmp/trusted" | awk '{print $2}')
  echo "collect_host_keys: ops at $addr:$port presents ED25519 $fp"
  if [ -n "$want_fp" ]; then
    [ "$fp" = "$want_fp" ] || die "ops fingerprint $fp differs from --ops-fingerprint $want_fp: not trusted, nothing written"
  else
    echo "Compare it with the ED25519 line on the ops console in the CloudStack UI (see the header of this script)."
    read -r -p "Does it match exactly? (yes/no) " answer
    [ "$answer" = yes ] || die "not confirmed: nothing written"
  fi
fi

# one connection to ops: its own key, then the others by ssh-keyscan over the
# internal network
targets=()
for vm in "${vms[@]}"; do [ "$vm" = ops ] || targets+=("$(vm_ip "$vm")"); done
VM_SSH_KNOWN_HOSTS="$tmp/trusted" vm_ssh ops \
  "cat /etc/ssh/ssh_host_ed25519_key.pub; ${targets[*]:+ssh-keyscan -T 10 -t ed25519 ${targets[*]} 2>/dev/null || true}" \
  >"$tmp/scan" || die "connection to ops failed"

own=$(head -1 "$tmp/scan" | awk '{print $1, $2}')
[ "ops $own" = "$(awk '{print $1, $2, $3}' "$tmp/trusted")" ] \
  || die "ops's key file differs from the key the connection was checked against"

# the new file: header, then one line per VM in a fixed order
{
  sed -n '/^#/p' "$kh" 2>/dev/null || true
  for vm in "${VM_NAMES[@]}"; do
    line=""
    case " ${vms[*]} " in
      *" $vm "*)
        if [ "$vm" = ops ]; then
          line="ops $own"
        else
          line=$(awk -v ip="$(vm_ip "$vm")" -v vm="$vm" '$1 == ip && $2 == "ssh-ed25519" {print vm, $2, $3; exit}' "$tmp/scan")
          [ -n "$line" ] || echo "collect_host_keys: $vm did not answer: its old line (if any) is kept" >&2
        fi ;;
    esac
    [ -n "$line" ] || line=$(grep "^$vm " "$kh" 2>/dev/null | head -1 || true)
    [ -z "$line" ] || echo "$line"
  done
} >"$tmp/new"
[ -s "$tmp/new" ] || die "nothing to write"
grep -q '^#' "$tmp/new" || sed -i '1i # SSH host keys of the Stage 2 VMs, keyed by VM name (infra/scripts/collect_host_keys.sh)' "$tmp/new"

for vm in "${VM_NAMES[@]}"; do
  old=$(grep "^$vm " "$kh" 2>/dev/null || true) new=$(grep "^$vm " "$tmp/new" || true)
  if [ "$old" = "$new" ]; then state=unchanged; elif [ -z "$old" ]; then state=new; else state=CHANGED; fi
  [ -z "$new$old" ] || echo "collect_host_keys: $vm $state"
done
cp "$tmp/new" "$kh"
echo "collect_host_keys: wrote ${kh#"$VM_SSH_REPO"/}; review 'git diff' and commit it"
