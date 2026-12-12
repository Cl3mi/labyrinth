#!/usr/bin/env bash
# shellcheck disable=SC2016 # single-quoted patterns are meant literally
# test_team_users.sh: team_users.sh and collect_host_keys.sh with ssh and
# ssh-keyscan replaced by stubs (no VM; the boot level runs them against a real
# one):
#   team_users.sh
#   - refuses before connecting: no key at all (the last team user), no key for
#     the invoking user, a bad file name or a reserved one, two key lines, a key
#     with options, an unknown VM, an unset public IP;
#   - the connection: ops directly on <public ip>:22; every other VM at its
#     address from infra/locals.tf through ops (ProxyCommand ssh -W to the public
#     IP); with an entry in the known hosts file strict host key checking with
#     HostKeyAlias=<vm>, also for the bastion hop; one ssh per VM;
#   - the remote command is sudo -n bash -s -- <vm> <dry> <user> <force>, the script on
#     stdin parses (bash -n) and carries every wanted key; --dry-run and --force
#     pass 1 in their position;
#   collect_host_keys.sh
#   - a first ops key whose fingerprint differs from --ops-fingerprint: refused,
#     nothing written; a matching one: ops and the answering VMs written, a VM
#     that does not answer keeps its old line; a known ops key is used without a
#     new keyscan; an ops key file that differs from the checked key: refused.
set -uo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
# shellcheck source-path=SCRIPTDIR source=../../tests/lib/test_envs.sh
source "$REPO/tests/lib/test_envs.sh"

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
fails=0
ok() { echo "ok   $1"; }
bad() { echo "FAIL $1"; fails=$((fails + 1)); }
expect() { if [ "$2" = "$3" ]; then ok "$1"; else bad "$1: expected [$2], actual [$3]"; fi; }

test_envs_dir "$tmp/envs"
mkdir -p "$tmp/bin" "$tmp/keys" "$tmp/unset-envs"
cp "$REPO"/deploy/envs/*.json "$tmp/unset-envs/"
# the placeholder the env files had before the first apply
sed -i -E 's/"public_ip": "[^"]*"/"public_ip": "s2-ip-unset"/' "$tmp/unset-envs"/*.json
for u in alice bob; do
  ssh-keygen -q -t ed25519 -N '' -C "test-$u" -f "$tmp/k-$u"
  cp "$tmp/k-$u.pub" "$tmp/keys/$u.pub"
done
for h in ops stg evil; do ssh-keygen -q -t ed25519 -N '' -C "root@$h" -f "$tmp/h-$h"; done

# stub ssh: one line per call in ssh.argv (arguments separated by " | "), stdin to
# ssh.stdin.<n>; prints STUB_SSH_OUT (a file) when set
cat >"$tmp/bin/ssh" <<STUB
#!/usr/bin/env bash
n=\$(( \$(wc -l <"$tmp/ssh.argv" 2>/dev/null || echo 0) + 1 ))
(IFS='|'; printf '%s\n' "\$*") >>"$tmp/ssh.argv"
cat >"$tmp/ssh.stdin.\$n"
[ -z "\${STUB_SSH_OUT:-}" ] || cat "\$STUB_SSH_OUT"
exit 0
STUB
# stub ssh-keyscan: records the call, prints STUB_KEYSCAN (a public key file) as
# "<host> <type> <key>"
cat >"$tmp/bin/ssh-keyscan" <<STUB
#!/usr/bin/env bash
echo "ssh-keyscan \$*" >>"$tmp/keyscan.calls"
host=\${!#}
[ -z "\${STUB_KEYSCAN:-}" ] || awk -v h="\$host" '{print h, \$1, \$2}' "\$STUB_KEYSCAN"
STUB
chmod +x "$tmp/bin/ssh" "$tmp/bin/ssh-keyscan"

reset() { rm -f "$tmp"/ssh.argv "$tmp"/ssh.stdin.* "$tmp/keyscan.calls"; }
# tu <env assignments...> -- <args>: team_users.sh with the stubs, exit code printed
tu() {
  local envs=()
  while [ "$1" != -- ]; do envs+=("$1"); shift; done
  shift
  env PATH="$tmp/bin:$PATH" DEPLOY_ENVS_DIR="$tmp/envs" TEAM_KEYS_DIR="$tmp/keys" VM_SSH_USER=alice \
    VM_SSH_KNOWN_HOSTS="$tmp/kh-none" "${envs[@]}" "$HERE/team_users.sh" "$@" </dev/null >"$tmp/out" 2>&1
  echo $?
}
calls() { if [ -f "$tmp/ssh.argv" ]; then wc -l <"$tmp/ssh.argv" | tr -d ' '; else echo 0; fi; }

echo "== team_users.sh: refusals before any connection"
refused() {
  local what=$1 pattern=$2 rc
  shift 2
  reset
  rc=$(tu "$@")
  if [ "$rc" -ne 0 ] && grep -q -- "$pattern" "$tmp/out" && [ ! -e "$tmp/ssh.argv" ]; then ok "refused: $what"
  else bad "refusal: $what (exit $rc, ssh calls $(calls)): $(cat "$tmp/out")"; fi
}
mkdir -p "$tmp/nokeys"
refused "no key at all (last team user)" "last team user" TEAM_KEYS_DIR="$tmp/nokeys" -- app-staging
refused "no key for the invoking user" "invoking user" VM_SSH_USER=carol -- app-staging
mkdir -p "$tmp/badname" "$tmp/reserved" "$tmp/twolines" "$tmp/options"
cp "$tmp/keys/alice.pub" "$tmp/badname/alice.pub"; cp "$tmp/keys/bob.pub" "$tmp/badname/Bob.pub"
refused "upper-case file name" "lower-case" TEAM_KEYS_DIR="$tmp/badname" -- app-staging
cp "$tmp/keys/alice.pub" "$tmp/reserved/alice.pub"; cp "$tmp/keys/bob.pub" "$tmp/reserved/deploy.pub"
refused "reserved user name" "reserved" TEAM_KEYS_DIR="$tmp/reserved" -- app-staging
cat "$tmp/keys/alice.pub" "$tmp/keys/bob.pub" >"$tmp/twolines/alice.pub"
refused "two key lines in one file" "exactly one key line" TEAM_KEYS_DIR="$tmp/twolines" -- app-staging
printf 'command="/bin/sh" %s\n' "$(cat "$tmp/keys/alice.pub")" >"$tmp/options/alice.pub"
refused "a key with options" "no options allowed" TEAM_KEYS_DIR="$tmp/options" -- app-staging
refused "unknown VM" "unknown VM" -- app-dev
refused "public IP not set" "public_ip" DEPLOY_ENVS_DIR="$tmp/unset-envs" -- app-staging

echo "== team_users.sh: connections"
reset
expect "ops and app-staging: exit 0" 0 "$(tu -- ops app-staging)"
expect "one ssh per VM" 2 "$(calls)"
ops_call=$(sed -n 1p "$tmp/ssh.argv") stg_call=$(sed -n 2p "$tmp/ssh.argv")
expect "ops: directly to the public IP, port 22" "yes no" \
  "$(grep -q -- '|-p|22|alice@192.0.2.7|sudo|-n|bash|-s|--|ops|0|alice|0$' <<<"$ops_call" && echo yes || echo no) $(grep -q ProxyCommand <<<"$ops_call" && echo yes || echo no)"
if grep -q -- '|alice@10.1.2.30|sudo|-n|bash|-s|--|app-staging|0|alice|0$' <<<"$stg_call" \
   && grep -q -- 'ProxyCommand=ssh .*-p 22 -W %h:%p alice@192.0.2.7|' <<<"$stg_call"; then
  ok "app-staging: 10.1.2.30 (infra/locals.tf) through ops on the public IP"
else bad "app-staging connection: $stg_call"; fi
expect "no known hosts entry: no HostKeyAlias" 0 "$(grep -c HostKeyAlias "$tmp/ssh.argv")"
script=$tmp/ssh.stdin.2
if bash -n "$script" 2>"$tmp/syntax"; then ok "remote script parses"; else bad "remote script: $(cat "$tmp/syntax")"; fi
keys_line=$(sed -n "s/^KEYS='\(.*\)'$/\1/p; /^KEYS='/,/'$/p" "$script" | tr -d "'" | sed 's/^KEYS=//')
expect "remote script carries both keys (base64)" "$(cat "$tmp/keys/alice.pub")|$(cat "$tmp/keys/bob.pub")" \
  "$(awk 'NF == 2 {print $2}' <<<"$keys_line" | while read -r b; do base64 -d <<<"$b"; echo; done | paste -sd'|')"
printf 'ops ssh-ed25519 AAAAops\napp-staging ssh-ed25519 AAAAstg\n' >"$tmp/kh"
reset
tu VM_SSH_KNOWN_HOSTS="$tmp/kh" -- --dry-run app-staging >/dev/null
call=$(cat "$tmp/ssh.argv")
if grep -q -- "-o|HostKeyAlias=app-staging|-o|UserKnownHostsFile=$tmp/kh|-o|StrictHostKeyChecking=yes|" <<<"$call" \
   && grep -q -- "ProxyCommand=ssh -o HostKeyAlias=ops -o UserKnownHostsFile=$tmp/kh -o StrictHostKeyChecking=yes " <<<"$call"; then
  ok "known hosts entries: strict checking with HostKeyAlias for the VM and the bastion hop"
else bad "known hosts options: $call"; fi
expect "--dry-run passes dry=1" yes "$(grep -q -- '|app-staging|1|alice|0$' <<<"$call" && echo yes || echo no)"
reset
tu -- --force app-staging >/dev/null
expect "--force passes force=1" yes "$(grep -q -- '|app-staging|0|alice|1$' "$tmp/ssh.argv" && echo yes || echo no)"
reset
tu VM_SSH_HOST=127.0.0.1 VM_SSH_PORT=22201 VM_SSH_OPTS="-o BatchMode=yes" -- app-prod >/dev/null
call=$(cat "$tmp/ssh.argv")
if grep -q -- '^-o|BatchMode=yes|.*|-p|22201|alice@127.0.0.1|' <<<"$call" && ! grep -q ProxyCommand <<<"$call"; then
  ok "test hooks: VM_SSH_OPTS first, VM_SSH_HOST/PORT, no bastion"
else bad "test hooks: $call"; fi

echo "== collect_host_keys.sh"
# ck <env assignments...> -- <args>
ck() {
  local envs=()
  while [ "$1" != -- ]; do envs+=("$1"); shift; done
  shift
  env PATH="$tmp/bin:$PATH" DEPLOY_ENVS_DIR="$tmp/envs" VM_SSH_USER=alice "${envs[@]}" \
    "$HERE/collect_host_keys.sh" "$@" </dev/null >"$tmp/out" 2>&1
  echo $?
}
fp_ops=$(ssh-keygen -l -f "$tmp/h-ops.pub" | awk '{print $2}')
key() { awk '{print $1, $2}' "$tmp/h-$1.pub"; }
printf '# header\napp-prod ssh-ed25519 AAAAold-prod\n' >"$tmp/kh-c"
cp "$tmp/kh-c" "$tmp/kh-c.orig"
reset
rc=$(ck VM_SSH_KNOWN_HOSTS="$tmp/kh-c" STUB_KEYSCAN="$tmp/h-evil.pub" -- --ops-fingerprint "$fp_ops")
expect "fingerprint mismatch: refused, file unchanged, no connection" "1 same 0" \
  "$rc $(cmp -s "$tmp/kh-c" "$tmp/kh-c.orig" && echo same || echo changed) $(calls)"
# what ops answers: its key file, then ssh-keyscan of app-staging only
{ cat "$tmp/h-ops.pub"; echo "10.1.2.30 $(key stg)"; } >"$tmp/scan-out"
reset
rc=$(ck VM_SSH_KNOWN_HOSTS="$tmp/kh-c" STUB_KEYSCAN="$tmp/h-ops.pub" STUB_SSH_OUT="$tmp/scan-out" -- --ops-fingerprint "$fp_ops")
expect "matching fingerprint: written" 0 "$rc"
expect "file content" "# header|ops $(key ops)|app-staging $(key stg)|app-prod ssh-ed25519 AAAAold-prod" "$(paste -sd'|' "$tmp/kh-c")"
if grep -q -- 'ssh-keyscan -T 10 -t ed25519 10.1.2.30 10.1.2.21 10.1.2.20' "$tmp/ssh.argv"; then ok "keyscan of the other VMs from ops (one connection)"
else bad "remote command: $(cat "$tmp/ssh.argv")"; fi
if grep -q 'db-prod did not answer' "$tmp/out"; then ok "a VM that does not answer is reported"; else bad "no-answer message: $(cat "$tmp/out")"; fi
cp "$tmp/kh-c" "$tmp/kh-c.before"
reset
rc=$(ck VM_SSH_KNOWN_HOSTS="$tmp/kh-c" STUB_SSH_OUT="$tmp/scan-out" -- ops app-staging)
expect "known ops key: used without a keyscan, file unchanged" "0 absent same" \
  "$rc $([ -e "$tmp/keyscan.calls" ] && echo called || echo absent) $(cmp -s "$tmp/kh-c" "$tmp/kh-c.before" && echo same || echo changed)"
if grep -q -- "HostKeyAlias=ops" "$tmp/ssh.argv"; then ok "the ops connection is checked against the known key"; else bad "ops connection: $(cat "$tmp/ssh.argv")"; fi
{ cat "$tmp/h-evil.pub"; echo "10.1.2.30 $(key stg)"; } >"$tmp/scan-evil"
reset
rc=$(ck VM_SSH_KNOWN_HOSTS="$tmp/kh-c" STUB_SSH_OUT="$tmp/scan-evil" -- ops)
expect "ops key file differs from the checked key: refused, file unchanged" "1 same" \
  "$rc $(cmp -s "$tmp/kh-c" "$tmp/kh-c.before" && echo same || echo changed)"

[ "$fails" -eq 0 ] || { echo "test_team_users: $fails check(s) failed"; exit 1; }
echo "test_team_users: all checks passed"
