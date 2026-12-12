#!/usr/bin/env bash
# infra/scripts/team_users.sh [--dry-run] [--force] <vm>...   (vm: ops app-staging db-prod app-prod)
#
# Brings the team users on running VMs in line with infra/team-keys/, without
# replacing a VM (the VMs' user data only acts at the first boot; new or rebuilt
# VMs get every key from it). Run it from a laptop on the VPN as an existing team
# user, after the key change is merged: one SSH connection per VM through the
# bastion (infra/scripts/vm_ssh_lib.sh), everything on the VM with sudo:
#
#   - every <user>.pub: the user is created as cloud-init creates team users
#     (home directory, group sudo, shell /bin/bash, password locked, sudo rule
#     "ALL=(ALL) NOPASSWD:ALL", ~/.ssh 0700 and authorized_keys 0600 with exactly
#     that key), or an existing one gets its authorized_keys rewritten (and is
#     re-enabled if it had been removed before);
#   - AllowUsers in /etc/ssh/sshd_config.d/10-team02.conf becomes the team users
#     + deploy (+ runner on ops), checked with `sshd -t` (the old file is put back
#     on an error), then ssh is reloaded (open sessions stay);
#   - a team user without a key file any more (in AllowUsers or in group sudo):
#     taken out of AllowUsers and group sudo, authorized_keys emptied, account
#     locked and expired, sudo rule removed; the home directory stays. Open sessions of that
#     user are not ended (sudo pkill -u <user> does that).
#
# Refuses (before connecting) when infra/team-keys/ has no key (that would remove
# the last team user) or none for you (you would lock yourself out), and when a
# key file name or content is invalid. On the VM it refuses when your own key in
# infra/team-keys/ differs from your current authorized_keys there (a wrong file
# would lock you out); --force changes it anyway. It warns when your checkout is
# behind origin/cloud-project (run `git fetch` first; for an addition, run it from
# the pull request's branch before merging). --dry-run connects and prints what
# would change without changing anything.
#
#   VM_SSH_USER    your user name on the VMs (default $USER); see vm_ssh_lib.sh for
#                  the host keys and the test hooks
#   TEAM_KEYS_DIR  replaces infra/team-keys (tests)
# shellcheck source-path=SCRIPTDIR
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
source "$HERE/vm_ssh_lib.sh"
KEYS_DIR=${TEAM_KEYS_DIR:-$VM_SSH_REPO/infra/team-keys}

usage() { sed -n '2p' "$0" | sed 's/^# //' >&2; exit 2; }
die() { echo "team_users: $*" >&2; exit 1; }

dry=0 force=0 vms=()
while [ $# -gt 0 ]; do
  case $1 in
    --dry-run) dry=1 ;;
    --force) force=1 ;;
    -*) usage ;;
    *) vm_valid "$1" || die "unknown VM '$1' (ops, app-staging, db-prod, app-prod)"; vms+=("$1") ;;
  esac
  shift
done
[ ${#vms[@]} -gt 0 ] || usage

me=$(vm_ssh_user)

# an old checkout would undo newer key changes on the VMs
if git -C "$VM_SSH_REPO" rev-parse -q --verify origin/cloud-project >/dev/null 2>&1; then
  behind=$(git -C "$VM_SSH_REPO" rev-list --count HEAD..origin/cloud-project 2>/dev/null || echo 0)
  [ "$behind" = 0 ] || echo "team_users: WARNING: HEAD is $behind commit(s) behind origin/cloud-project: key changes merged there are not in your infra/team-keys/ (git fetch; git log HEAD..origin/cloud-project -- infra/team-keys)" >&2
fi

# the wanted team users: "<user> <base64 of the key line>", sorted by name (the
# same name rule as the plan's precondition in infra/vms.tf)
payload=""
shopt -s nullglob
files=("$KEYS_DIR"/*.pub)
shopt -u nullglob
[ ${#files[@]} -gt 0 ] || die "no key in ${KEYS_DIR#"$VM_SSH_REPO"/}/: refusing to remove the last team user"
for f in "${files[@]}"; do
  u=$(basename "$f" .pub)
  [[ $u =~ ^[a-z][a-z0-9-]{0,30}$ ]] || die "$f: the user name must be lower-case letters, digits and '-', starting with a letter"
  case $u in root|deploy|runner|ubuntu) die "$f: '$u' is reserved" ;; esac
  [ "$(grep -cv '^[[:space:]]*$' "$f")" = 1 ] || die "$f: must hold exactly one key line"
  key=$(grep -v '^[[:space:]]*$' "$f" | sed 's/^[[:space:]]*//; s/[[:space:]]*$//')
  [[ $key =~ ^(ssh-ed25519|ssh-rsa|ecdsa-sha2-nistp(256|384|521)|sk-ssh-ed25519@openssh\.com|sk-ecdsa-sha2-nistp256@openssh\.com)\  ]] \
    || die "$f: not an SSH public key line (no options allowed)"
  ssh-keygen -l -f "$f" >/dev/null 2>&1 || die "$f: ssh-keygen cannot read the key"
  payload+="$u $(printf '%s' "$key" | base64 -w0)"$'\n'
done
grep -q "^$me " <<<"$payload" \
  || die "no key for you ('$me', VM_SSH_USER) in ${KEYS_DIR#"$VM_SSH_REPO"/}/: refusing to remove the invoking user"

echo "team_users: wanted on ${vms[*]}: $(cut -d' ' -f1 <<<"$payload" | paste -sd' ')$([ "$dry" = 1 ] && echo ' (dry run)')"

# The script that runs on the VM as root (sudo bash -s, arguments: <vm> <dry>
# <invoking user>), with the wanted users in KEYS (names and base64: no quote can
# occur in them).
remote_script() {
  printf "KEYS='%s'\n" "$payload"
  cat <<'REMOTE'
set -euo pipefail
PATH=/usr/sbin:/usr/bin:/sbin:/bin
vm=$1 dry=$2 me=$3 force=$4
log() { printf '[%s] %s\n' "$vm" "$*"; }
die() { printf '[%s] ERROR: %s\n' "$vm" "$*" >&2; exit 1; }
act() { if [ "$dry" = 1 ]; then log "would: $*"; else "$@"; fi; }
# act_quiet: as act, the command's own output dropped (never the "would:" line)
act_quiet() { if [ "$dry" = 1 ]; then log "would: $*"; else "$@" >/dev/null; fi; }

conf=/etc/ssh/sshd_config.d/10-team02.conf
cisudo=/etc/sudoers.d/90-cloud-init-users
sudoers=/etc/sudoers.d/91-team02-users
[ "$(cat /etc/team02/name 2>/dev/null)" = "$vm" ] || die "this host is not $vm (/etc/team02/name: $(cat /etc/team02/name 2>/dev/null || echo missing))"
[ -f "$conf" ] || die "$conf missing"

declare -A want=()
while read -r u k; do
  [ -n "$u" ] || continue
  want[$u]=$(printf '%s' "$k" | base64 -d)
done <<<"$KEYS"
[ ${#want[@]} -gt 0 ] || die "no team user given: refusing to remove the last one"
[ -n "${want[$me]:-}" ] || die "no key for the invoking user $me: refusing to remove it"
names=$(printf '%s\n' "${!want[@]}" | sort | paste -sd' ')
grep -q '^AllowUsers ' "$conf" || die "no AllowUsers line in $conf: not a host set up by our cloud-init"

# your own key: a file that differs from what you log in with now would lock you
# out if it is wrong (typo, other laptop's key)
myhome=$(getent passwd "$me" | cut -d: -f6)
if [ "$(cat "$myhome/.ssh/authorized_keys" 2>/dev/null)" != "${want[$me]}" ]; then
  [ "$force" = 1 ] || die "your key in infra/team-keys/$me.pub differs from your current authorized_keys on $vm: refusing to change your own login (check the file; --force changes it anyway)"
  log "WARNING: changing the invoking user's own key (--force)"
fi

system="deploy"
[ "$vm" = ops ] && system="deploy runner"

# 1. wanted users: create or update
for u in $names; do
  key=${want[$u]}
  if ! id -u "$u" >/dev/null 2>&1; then
    log "creating user $u"
    act useradd -m -s /bin/bash -G sudo "$u"
    act_quiet passwd -l "$u"
  else
    # as cloud-init leaves a team user: group sudo, shell bash, password locked,
    # no expiry (a user removed before and now back in the team)
    shadow=$(getent shadow "$u")
    if [ "$(getent passwd "$u" | cut -d: -f7)" != /bin/bash ] || ! id -nG "$u" | tr ' ' '\n' | grep -qx sudo \
       || [ -n "$(cut -d: -f8 <<<"$shadow")" ]; then
      log "user $u: shell, group sudo, expiry as for every team user"
      act usermod -s /bin/bash -a -G sudo -e '' "$u"
    fi
    case $(cut -d: -f2 <<<"$shadow") in
      '!'*) ;;
      *) log "user $u: password locked"; act_quiet passwd -l "$u" ;;
    esac
  fi
  if [ "$dry" = 1 ] && ! id -u "$u" >/dev/null 2>&1; then
    log "would: write ~$u/.ssh/authorized_keys"
    continue
  fi
  home=$(getent passwd "$u" | cut -d: -f6)
  if [ "$(cat "$home/.ssh/authorized_keys" 2>/dev/null)" != "$key" ]; then
    log "authorized_keys of $u: set to infra/team-keys/$u.pub"
    if [ "$dry" = 0 ]; then
      install -d -m 0700 -o "$u" -g "$u" "$home/.ssh"
      tmp=$(mktemp)
      printf '%s\n' "$key" >"$tmp"
      install -m 0600 -o "$u" -g "$u" "$tmp" "$home/.ssh/authorized_keys"
      rm -f "$tmp"
    fi
  fi
done

# 2. users to remove: team users on the host (AllowUsers, group sudo) without a key
current=$(sed -n 's/^AllowUsers //p' "$conf" | head -1)
sudoers_group=$(getent group sudo | cut -d: -f4 | tr ',' ' ')
gone=""
for u in $(tr ' ' '\n' <<<"$current $sudoers_group" | sed '/^$/d' | sort -u); do
  case " $system ubuntu " in *" $u "*) continue ;; esac
  [ -n "${want[$u]:-}" ] || gone="$gone $u"
done

# 3. sudo rules: the rule cloud-init writes, for the wanted users that have none
# in cloud-init's own file, in a file of ours (checked with visudo); the rules of
# removed users taken out of cloud-init's file
tmp=$(mktemp)
added=""
for u in $names; do grep -q "^$u " "$cisudo" 2>/dev/null || added="$added $u"; done
{
  echo "# Team users added after the first boot (infra/scripts/team_users.sh, from"
  echo "# infra/team-keys/); the same rule cloud-init writes for the others"
  for u in $added; do echo "$u ALL=(ALL) NOPASSWD:ALL"; done
} >"$tmp"
if ! cmp -s "$tmp" "$sudoers"; then
  visudo -cqf "$tmp" || die "sudo rules do not check out"
  log "sudo rules in $sudoers:${added:- none}"
  act install -m 0440 -o root -g root "$tmp" "$sudoers"
fi
rm -f "$tmp"
for u in $gone; do
  if [ -f "$cisudo" ] && grep -q "^$u " "$cisudo"; then
    tmp=$(mktemp)
    grep -v -e "^# User rules for $u\$" -e "^$u " "$cisudo" >"$tmp" || true
    visudo -cqf "$tmp" || die "sudo rules without $u do not check out"
    log "sudo rule of $u removed from $cisudo"
    act install -m 0440 -o root -g root "$tmp" "$cisudo"
    rm -f "$tmp"
  fi
done

# 4. AllowUsers, checked with sshd -t, then ssh reloaded
allow="$names $system"
if [ "$current" != "$allow" ]; then
  log "AllowUsers: [$current] -> [$allow]"
  if [ "$dry" = 0 ]; then
    cp -p "$conf" "$conf.bak"
    sed -i "s/^AllowUsers .*/AllowUsers $allow/" "$conf"
    if ! sshd -t; then
      mv "$conf.bak" "$conf"
      die "sshd -t failed: AllowUsers left as it was"
    fi
    rm -f "$conf.bak"
    systemctl reload ssh.service
  fi
fi

# 5. removed users: no key, out of group sudo, account locked and expired (the
# home stays)
for u in $gone; do
  log "removing $u: authorized_keys emptied, out of group sudo, account locked and expired"
  if [ "$dry" = 0 ]; then
    home=$(getent passwd "$u" | cut -d: -f6)
    [ ! -f "$home/.ssh/authorized_keys" ] || : >"$home/.ssh/authorized_keys"
    gpasswd -d "$u" sudo >/dev/null 2>&1 || true
    usermod -L -e 1 "$u"
  fi
done

log "done: AllowUsers $allow"
REMOTE
}

rc=0
for vm in "${vms[@]}"; do
  echo "team_users: == $vm"
  if ! remote_script | vm_ssh "$vm" sudo -n bash -s -- "$vm" "$dry" "$me" "$force"; then
    echo "team_users: $vm FAILED" >&2
    rc=1
    break
  fi
done
exit "$rc"
