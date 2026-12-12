#!/usr/bin/env bash
# tests/boot/team_users_local.sh [role]: B-05 on a VM booted by boot_local.sh
# (default app = app-prod; its test team user "tester" came from cloud-init).
# Runs the laptop scripts against it through their test hooks (VM_SSH_HOST and
# VM_SSH_PORT: the forwarded SSH port, no bastion):
#   1. collect_host_keys.sh: a wrong --ops-fingerprint is refused and nothing is
#      written; the right one writes ops and the VM (ssh-keyscan from "ops", here
#      the VM itself on its internal address), both equal to the VM's own
#      /etc/ssh/ssh_host_ed25519_key.pub. Every later connection of
#      team_users.sh is checked strictly against that file.
#   2. team_users.sh with a second key "newbie": before it, newbie's login is
#      refused (negative control); --dry-run changes nothing; then newbie logs in
#      and has sudo, user, groups, shell, locked password, sudo rule, home and
#      ~/.ssh modes as cloud-init gave tester, AllowUsers = team users + deploy;
#      a second run changes nothing.
#   2b. refusals on the VM: tester's own key in the file differs from the one tester
#      logs in with; the AllowUsers line is missing (put back afterwards);
#   3. newbie's key removed: login refused, AllowUsers without newbie, account
#      expired, authorized_keys empty, no sudo rule, home kept.
#   4. newbie's key back: login and sudo work again.
# One line per check, "ok ..." or "FAIL ...: expected [...], actual [...]".
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
role=${1:-app}
work="$REPO/tests/out/boot/$role"
# shellcheck disable=SC1091
source "$work/vm.env"
fails=0
t="$work/team-users"
rm -rf "$t"
mkdir -p "$t/keys"

expect() {
  if [ "$2" = "$3" ]; then echo "ok   $1"; else printf 'FAIL %s: expected [%s], actual [%s]\n' "$1" "$2" "$3"; fails=$((fails + 1)); fi
}
# as_user <user> <key> <command>: login as that user (the host key is not the
# point here); prints "refused" when the login fails
as_user() {
  ssh -i "$2" -o IdentitiesOnly=yes -p "$SSH_PORT" -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null \
    -o LogLevel=ERROR -o ConnectTimeout=10 -o BatchMode=yes "$1@127.0.0.1" "$3" 2>/dev/null || echo refused
}
vm() { as_user "$TEST_USER" "$KEY" "$1"; }
sorted() { tr ' ' '\n' | sed '/^$/d' | sort | tr '\n' ' ' | sed 's/ $//'; }

# the laptop scripts, pointed at the boot VM, as tester
export VM_SSH_HOST=127.0.0.1 VM_SSH_PORT=$SSH_PORT VM_SSH_USER=$TEST_USER
export VM_SSH_OPTS="-i $KEY -o IdentitiesOnly=yes -o BatchMode=yes -o LogLevel=ERROR"
export VM_SSH_KNOWN_HOSTS="$t/known_hosts" TEAM_KEYS_DIR="$t/keys"

echo "== 1. host keys (collect_host_keys.sh)"
printf '# test known hosts\n' >"$VM_SSH_KNOWN_HOSTS"
vm_key=$(vm "awk '{print \$1, \$2}' /etc/ssh/ssh_host_ed25519_key.pub")
fp=$(ssh-keygen -l -f <(echo "$vm_key") | awk '{print $2}')
wrong=$(ssh-keygen -q -t ed25519 -N '' -f "$t/wrong" && ssh-keygen -l -f "$t/wrong.pub" | awk '{print $2}')
rc=0
"$REPO/infra/scripts/collect_host_keys.sh" --ops-fingerprint "$wrong" ops "$NAME" >"$t/collect.out" 2>&1 || rc=$?
expect "wrong ops fingerprint: refused, file unchanged" "1 # test known hosts" "$rc $(paste -sd'|' "$VM_SSH_KNOWN_HOSTS")"
rc=0
"$REPO/infra/scripts/collect_host_keys.sh" --ops-fingerprint "$fp" ops "$NAME" >"$t/collect.out" 2>&1 || rc=$?
sed 's/^/  /' "$t/collect.out"
expect "collect_host_keys exit" 0 "$rc"
expect "known hosts: ops and $NAME = the VM's own key" "ops $vm_key|$NAME $vm_key" "$(grep -v '^#' "$VM_SSH_KNOWN_HOSTS" | paste -sd'|')"

echo "== 2. a second team user"
cp "$work/keys/tester.pub" "$t/keys/tester.pub"
ssh-keygen -q -t ed25519 -N '' -C "boot-test-newbie" -f "$t/newbie"
expect "negative control: newbie before the sync" "refused" "$(as_user newbie "$t/newbie" true)"
cp "$t/newbie.pub" "$t/keys/newbie.pub"
rc=0
"$REPO/infra/scripts/team_users.sh" --dry-run "$NAME" >"$t/dry.out" 2>&1 || rc=$?
sed 's/^/  /' "$t/dry.out"
expect "dry run: exit 0, nothing created" "0 absent" "$rc $(vm 'id newbie >/dev/null 2>&1 && echo present || echo absent')"
expect "dry run: shows the password lock" "1" "$(grep -c 'would: passwd -l newbie' "$t/dry.out" || true)"
expect "dry run: AllowUsers unchanged" "deploy tester" "$(vm "sudo sshd -T | sed -n 's/^allowusers //p'" | sorted)"
rc=0
"$REPO/infra/scripts/team_users.sh" "$NAME" >"$t/add.out" 2>&1 || rc=$?
sed 's/^/  /' "$t/add.out"
expect "team_users.sh exit" 0 "$rc"
expect "newbie: login and sudo" "newbie root" "$(as_user newbie "$t/newbie" 'whoami; sudo -n whoami' | paste -sd' ')"
expect "AllowUsers (sshd -T)" "deploy newbie tester" "$(vm "sudo sshd -T | sed -n 's/^allowusers //p'" | sorted)"
expect "AllowUsers line as cloud-init writes it" "AllowUsers newbie tester deploy" "$(vm "grep '^AllowUsers ' /etc/ssh/sshd_config.d/10-team02.conf")"
# newbie as cloud-init made tester: compare the two users field by field
same() {
  local what=$1 cmd=$2 a b
  a=$(vm "${cmd//@U@/tester}" | sed 's/tester/USER/g') b=$(vm "${cmd//@U@/newbie}" | sed 's/newbie/USER/g')
  expect "newbie like tester: $what" "$a" "$b"
}
same "groups (without the own group)" "id -nG @U@ | tr ' ' '\n' | grep -vx @U@ | sort | paste -sd' '"
same "shell" "getent passwd @U@ | cut -d: -f7"
same "password field (locked)" "sudo getent shadow @U@ | cut -d: -f2 | cut -c1"
same "expiry" "sudo getent shadow @U@ | cut -d: -f8"
same "home, ~/.ssh, authorized_keys: owner and mode" "sudo stat -c '%U:%G %a' ~@U@ ~@U@/.ssh ~@U@/.ssh/authorized_keys | paste -sd' '"
same "sudo rule" "sudo sudo -l -U @U@ | sed -n '/may run/,\$p' | sed 1d | sed 's/^ *//'"
expect "newbie's authorized_keys = newbie.pub" "$(cat "$t/newbie.pub")" "$(vm 'sudo cat ~newbie/.ssh/authorized_keys')"
expect "sudoers files check out" "ok" "$(vm 'sudo visudo -cq && echo ok')"
"$REPO/infra/scripts/team_users.sh" "$NAME" >"$t/again.out" 2>&1 || true
expect "second run: no change" "0" "$(grep -cE 'creating|authorized_keys of|AllowUsers:|sudo rules:|removing|user .*:' "$t/again.out" || true)"

echo "== 2b. refusals on the VM"
cp "$t/newbie.pub" "$t/keys/tester.pub"
rc=0
"$REPO/infra/scripts/team_users.sh" "$NAME" >"$t/own.out" 2>&1 || rc=$?
expect "own key in the file differs from the login: refused" "1 1" "$rc $(grep -c 'differs from your current authorized_keys' "$t/own.out" || true)"
expect "tester's authorized_keys unchanged after the refusal" "$(cat "$work/keys/tester.pub")" "$(vm 'cat ~/.ssh/authorized_keys')"
cp "$work/keys/tester.pub" "$t/keys/tester.pub"
vm "sudo cp -p /etc/ssh/sshd_config.d/10-team02.conf /root/10-team02.conf.keep && sudo sed -i '/^AllowUsers /d' /etc/ssh/sshd_config.d/10-team02.conf" >/dev/null
rc=0
"$REPO/infra/scripts/team_users.sh" "$NAME" >"$t/noallow.out" 2>&1 || rc=$?
vm "sudo cp -p /root/10-team02.conf.keep /etc/ssh/sshd_config.d/10-team02.conf && sudo rm /root/10-team02.conf.keep" >/dev/null
expect "no AllowUsers line: refused" "1 1" "$rc $(grep -c 'no AllowUsers line' "$t/noallow.out" || true)"

echo "== 3. newbie removed"
rm "$t/keys/newbie.pub"
rc=0
"$REPO/infra/scripts/team_users.sh" "$NAME" >"$t/remove.out" 2>&1 || rc=$?
sed 's/^/  /' "$t/remove.out"
expect "team_users.sh exit" 0 "$rc"
expect "newbie: login refused" "refused" "$(as_user newbie "$t/newbie" true)"
expect "tester still logs in" "tester" "$(vm whoami)"
expect "AllowUsers (sshd -T)" "deploy tester" "$(vm "sudo sshd -T | sed -n 's/^allowusers //p'" | sorted)"
expect "newbie: expired, authorized_keys empty, home kept" "1 0 yes" \
  "$(vm "sudo getent shadow newbie | cut -d: -f8; sudo stat -c %s ~newbie/.ssh/authorized_keys; test -d ~newbie && echo yes" | paste -sd' ')"
expect "newbie: no sudo rule" "no" "$(vm "sudo sudo -l -U newbie | grep -q NOPASSWD && echo yes || echo no")"
expect "sudoers files check out" "ok" "$(vm 'sudo visudo -cq && echo ok')"

echo "== 4. newbie back"
cp "$t/newbie.pub" "$t/keys/newbie.pub"
"$REPO/infra/scripts/team_users.sh" "$NAME" >"$t/readd.out" 2>&1 || true
expect "newbie: login and sudo again" "newbie root" "$(as_user newbie "$t/newbie" 'whoami; sudo -n whoami' | paste -sd' ')"
expect "newbie: no expiry" "" "$(vm "sudo getent shadow newbie | cut -d: -f8")"

rm -rf "$t"
[ "$fails" -eq 0 ] || { echo "team_users_local: $fails check(s) failed"; exit 1; }
echo "team_users_local: all checks passed"
