#!/usr/bin/env bash
# test_deploy.sh: deploy.sh without any host (--dry-run). Checks the order of
# the steps per environment, that the autoscaler pause file is removed by the
# trap (also after a failure), that no rendered env file or secret is left or
# printed, and the refusals: a tag instead of a digest, the committed public_ip
# placeholder, a missing or empty secret, prod without deploy/db/backup/age.pub or
# with one that holds no age public key line.
# Registry login (private image): with GHCR_TOKEN the activate step gets
# --ghcr-login <GHCR_USER> and the token on its stdin, through a stub ssh that
# records every command line; the token is never in a command line or the output.
# Without the token activate runs as before (public image).
# with_deploy_key.sh: host keys from SSH_KNOWN_HOSTS when set and not empty, else
# from infra/known_hosts, refused when neither has an entry.
# Prod runs from a copy of the needed repo parts with a test age.pub, the cases
# without age.pub from a second copy with it removed (the repo has the team's).
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
# shellcheck source-path=SCRIPTDIR source=../../tests/lib/test_envs.sh
source "$REPO/tests/lib/test_envs.sh"

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
test_envs_dir "$tmp/envs"
fails=0
ok() { echo "ok   $1"; }
bad() { echo "FAIL $1"; fails=$((fails + 1)); }

export DB_OWNER_PASSWORD=s2t-owner-secret DB_APP_PASSWORD=s2t-app-secret DB_MONITOR_PASSWORD=s2t-mon-secret
export S3_ACCESS_KEY=s2t-ak S3_SECRET_KEY=s2t-sk-secret NTFY_TOPIC=s2t-topic-secret
export GRAFANA_ADMIN_USER=s2t-admin GRAFANA_ADMIN_PASSWORD=s2t-grafana-secret
digest="sha256:$(printf '%064d' 7)"

run() { TMPDIR=$tmp/t DEPLOY_ENVS_DIR=$tmp/envs "$HERE/deploy.sh" "$@"; }
mkdir -p "$tmp/t" "$tmp/repo/Labyrinth.Server/src/main/resources/db" "$tmp/repo/tests"
cp -r "$REPO/deploy" "$tmp/repo/deploy"
cp -r "$REPO/Labyrinth.Server/src/main/resources/db/migration" "$tmp/repo/Labyrinth.Server/src/main/resources/db/"
cp -r "$REPO/tests/security" "$tmp/repo/tests/"
cp -r "$tmp/repo" "$tmp/noage"
rm -f "$tmp/noage/deploy/db/backup/age.pub"
run_without_age() { TMPDIR=$tmp/t DEPLOY_ENVS_DIR=$tmp/envs "$tmp/noage/deploy/scripts/deploy.sh" "$@"; }
# the example recipient from the age README (a public key, not a secret)
AGE_TEST_PUB=age1ql3z7hjy54pw3hyww5ayyfg7zqgvc7w3j2elw8zmrj2kg5sfn9aqmcac8p
echo "# public key: $AGE_TEST_PUB" >"$tmp/repo/deploy/db/backup/age.pub"
run_with_age() { TMPDIR=$tmp/t DEPLOY_ENVS_DIR=$tmp/envs "$tmp/repo/deploy/scripts/deploy.sh" "$@"; }

# order: line number of the first line matching each pattern, strictly increasing
in_order() {
  local file=$1 last=0 n p
  shift
  for p in "$@"; do
    n=$(grep -n -m1 -- "$p" "$file" | cut -d: -f1 || true)
    if [ -z "$n" ] || [ "$n" -le "$last" ]; then echo "  not in order or missing: $p" >&2; return 1; fi
    last=$n
  done
}

run_with_age prod "$digest" --dry-run >"$tmp/prod.out" 2>&1 || { cat "$tmp/prod.out"; bad "prod dry run exits 0"; }
if in_order "$tmp/prod.out" '^\[db-prod\] copy' 'db-prod.*host_steps.sh activate node-exporter alloy' \
     'db-prod.*host_steps.sh agents node-exporter alloy' \
     'db-prod.*host_steps.sh db prod --exporter' 'db-prod.*units db/backup/labyrinth-backup.service' 'host_audit.sh db-prod' \
     '^\[app-prod\] copy' 'app-prod.*host_steps.sh activate node-exporter cadvisor alloy' 'app-prod.*agents node-exporter cadvisor alloy' \
     'app-prod.*host_steps.sh pause' 'app-prod.*host_steps.sh app prod 2 2 10$' \
     'app-prod.*units app/autoscaler/labyrinth-autoscaler.service' 'host_audit.sh app-prod' \
     'autoscaler.pause'; then
  ok "prod: db-prod (activate, agents, db, migration, exporter, backup units) before app-prod (activate, agents, pause, rollout, units, audit), pause removed last"
else bad "prod step order"; fi

run_without_age staging "$digest" --no-drain --dry-run >"$tmp/staging.out" 2>&1 || { cat "$tmp/staging.out"; bad "staging dry run exits 0"; }
if in_order "$tmp/staging.out" 'app-staging.*activate node-exporter$' 'app-staging.*agents node-exporter$' 'app-staging.*db staging$' \
     'app-staging.*pause' 'app-staging.*app staging 1 1 1 --no-drain' 'host_audit.sh app-staging' 'autoscaler.pause'; then
  ok "staging: agents (node-exporter only), db, pause, app with --no-drain, audit, pause removed"
else bad "staging step order"; fi

run ops --dry-run >"$tmp/ops.out" 2>&1 || { cat "$tmp/ops.out"; bad "ops dry run exits 0"; }
if in_order "$tmp/ops.out" 'ops.*activate node-exporter cadvisor alloy' 'ops.*agents node-exporter cadvisor alloy' 'host_steps.sh ops' 'host_audit.sh ops' \
   && ! grep -q 'pause' "$tmp/ops.out"; then
  ok "ops: agents, ops stack, audit, no autoscaler"
else bad "ops step order"; fi

if grep -qh -e 'secret' "$tmp"/*.out; then bad "a secret value appears in the output"; else ok "no secret value in the output"; fi
if [ -z "$(find "$tmp/t" -mindepth 1 -print -quit)" ]; then ok "no rendered file left in TMPDIR"; else bad "files left in TMPDIR: $(ls -A "$tmp/t")"; fi

expect_refusal() {
  local what=$1 pattern=$2 rc=0
  shift 2
  "$@" >"$tmp/r.out" 2>&1 || rc=$?
  if [ "$rc" -ne 0 ] && grep -q -- "$pattern" "$tmp/r.out"; then ok "refused: $what"; else cat "$tmp/r.out"; bad "refusal: $what (exit $rc)"; fi
}
expect_refusal "a tag instead of a digest" "digest must be" run staging latest --dry-run
# the placeholder the env files had before the first apply
mkdir -p "$tmp/unset-envs" && cp "$REPO"/deploy/envs/*.json "$tmp/unset-envs/"
sed -i -E 's/"public_ip": "[^"]*"/"public_ip": "s2-ip-unset"/' "$tmp/unset-envs"/*.json
expect_refusal "public_ip placeholder" "public_ip of staging" \
  env TMPDIR="$tmp/t" DEPLOY_ENVS_DIR="$tmp/unset-envs" "$HERE/deploy.sh" staging "$digest" --dry-run
expect_refusal "missing secret" "DB_MONITOR_PASSWORD" env -u DB_MONITOR_PASSWORD TMPDIR="$tmp/t" DEPLOY_ENVS_DIR="$tmp/envs" "$tmp/repo/deploy/scripts/deploy.sh" prod "$digest" --dry-run
expect_refusal "empty secret (undefined GitHub secret)" "DB_APP_PASSWORD" env DB_APP_PASSWORD= TMPDIR="$tmp/t" DEPLOY_ENVS_DIR="$tmp/envs" "$tmp/repo/deploy/scripts/deploy.sh" prod "$digest" --dry-run
expect_refusal "prod without age.pub" "age.pub is not committed" run_without_age prod "$digest" --dry-run
for badpub in "age1short0" "# public key: ${AGE_TEST_PUB}x" "AGE-SECRET-KEY-1" ""; do
  printf '%s\n' "$badpub" >"$tmp/repo/deploy/db/backup/age.pub"
  expect_refusal "prod with age.pub [$badpub]" "no age public key line" run_with_age prod "$digest" --dry-run
done
echo "$AGE_TEST_PUB" >"$tmp/repo/deploy/db/backup/age.pub"
if run_with_age prod "$digest" --dry-run >"$tmp/r.out" 2>&1; then ok "prod with a bare recipient line in age.pub"
else cat "$tmp/r.out"; bad "prod with a bare recipient line in age.pub"; fi
if grep -q 'WARNING: deploy/db/backup/age.pub' "$tmp/staging.out"; then ok "staging without age.pub: warning only"; else bad "staging without age.pub: warning"; fi
if [ -z "$(find "$tmp/t" -mindepth 1 -print -quit)" ]; then ok "no rendered file left after the refusals"; else bad "files left after a refusal"; fi

echo "== registry login"
GHCR_TEST_TOKEN=s2t-ghcr-token-secret
GHCR_TOKEN=$GHCR_TEST_TOKEN GHCR_USER=s2t-actor run staging "$digest" --dry-run >"$tmp/ghcr-dry.out" 2>&1 \
  || { cat "$tmp/ghcr-dry.out"; bad "staging dry run with GHCR_TOKEN exits 0"; }
if grep -q "^\[app-staging\] .*host_steps.sh activate --ghcr-login 's2t-actor' node-exporter (token on stdin)$" "$tmp/ghcr-dry.out"; then
  ok "dry run with GHCR_TOKEN: activate with --ghcr-login"
else bad "dry run with GHCR_TOKEN: activate line: $(grep activate "$tmp/ghcr-dry.out")"; fi
expect_refusal "GHCR_TOKEN without a valid GHCR_USER" "GHCR_USER" \
  env GHCR_TOKEN=x GHCR_USER="a;b" TMPDIR="$tmp/t" DEPLOY_ENVS_DIR="$tmp/envs" "$HERE/deploy.sh" staging "$digest" --dry-run

# a stub ssh: records each command line and the stdin of the activate call, and
# fails the agents step, so the deploy stops right after activate
mkdir -p "$tmp/bin"
cat >"$tmp/bin/ssh" <<STUB
#!/usr/bin/env bash
printf '%s\n' "ssh \$*" >>"$tmp/ssh.argv"
case "\$*" in
  *"host_steps.sh activate"*) cat >"$tmp/activate.stdin" ;;
  *"host_steps.sh agents"*) exit 1 ;;
  *) cat >/dev/null ;;
esac
exit 0
STUB
chmod +x "$tmp/bin/ssh"
: >"$tmp/key"
real_run() {
  rm -f "$tmp/ssh.argv" "$tmp/activate.stdin"
  PATH="$tmp/bin:$PATH" DEPLOY_SSH_KEY_FILE="$tmp/key" DEPLOY_KNOWN_HOSTS="$tmp/key" "$@" \
    TMPDIR="$tmp/t" DEPLOY_ENVS_DIR="$tmp/envs" "$HERE/deploy.sh" staging "$digest" </dev/null >"$tmp/real.out" 2>&1 || true
}
real_run env GHCR_TOKEN="$GHCR_TEST_TOKEN" GHCR_USER=s2t-actor
if grep -q "host_steps.sh activate --ghcr-login 's2t-actor' node-exporter$" "$tmp/ssh.argv"; then ok "with GHCR_TOKEN: activate runs with --ghcr-login"
else bad "with GHCR_TOKEN: activate command: $(grep activate "$tmp/ssh.argv")"; fi
if [ "$(cat "$tmp/activate.stdin" 2>/dev/null)" = "$GHCR_TEST_TOKEN" ]; then ok "with GHCR_TOKEN: the token reaches activate on stdin"
else bad "with GHCR_TOKEN: activate stdin: [$(cat "$tmp/activate.stdin" 2>/dev/null)]"; fi
if grep -q "$GHCR_TEST_TOKEN" "$tmp/ssh.argv" "$tmp/real.out"; then bad "the token appears in an ssh command line or the output"
else ok "token never in an ssh command line or the output"; fi
real_run env -u GHCR_TOKEN -u GHCR_USER
if grep -q "host_steps.sh activate node-exporter$" "$tmp/ssh.argv" && [ ! -s "$tmp/activate.stdin" ]; then
  ok "without GHCR_TOKEN: activate as before, nothing on stdin"
else bad "without GHCR_TOKEN: activate command: $(grep activate "$tmp/ssh.argv"), stdin [$(cat "$tmp/activate.stdin" 2>/dev/null)]"; fi
if [ -z "$(find "$tmp/t" -mindepth 1 -print -quit)" ]; then ok "no rendered file left after the stubbed deploys"; else bad "files left after the stubbed deploys"; fi

echo "== host keys for with_deploy_key.sh"
# kh_case <name> <expected known_hosts content or REFUSED> <env assignments...>
printf '# header only\n\n' >"$tmp/kh-empty"
printf '# header\napp-staging ssh-ed25519 AAAAfile\n' >"$tmp/kh-file"
# shellcheck disable=SC2016 # the variables expand in the command's shell
kh_case() {
  local name=$1 want=$2 got rc=0
  shift 2
  got=$(env "$@" DEPLOY_SSH_KEY=k "$HERE/with_deploy_key.sh" sh -c 'cat "$DEPLOY_KNOWN_HOSTS"' 2>"$tmp/kh.err") || rc=$?
  if [ "$want" = REFUSED ]; then
    if [ "$rc" -ne 0 ] && grep -q 'no host keys' "$tmp/kh.err"; then ok "known hosts: $name: refused"
    else bad "known hosts: $name: expected a refusal, got exit $rc [$got]"; fi
  elif [ "$rc" -eq 0 ] && [ "$got" = "$want" ]; then ok "known hosts: $name"
  else bad "known hosts: $name: expected [$want], actual [$got] (exit $rc: $(cat "$tmp/kh.err"))"; fi
}
kh_case "variable set wins over the file" "app-staging ssh-ed25519 AAAAvar" \
  SSH_KNOWN_HOSTS="app-staging ssh-ed25519 AAAAvar" DEPLOY_KNOWN_HOSTS_FILE="$tmp/kh-file"
kh_case "variable empty: the file" "$(cat "$tmp/kh-file")" SSH_KNOWN_HOSTS= DEPLOY_KNOWN_HOSTS_FILE="$tmp/kh-file"
kh_case "variable unset: the file" "$(cat "$tmp/kh-file")" -u SSH_KNOWN_HOSTS DEPLOY_KNOWN_HOSTS_FILE="$tmp/kh-file"
kh_case "variable empty, file without entries" REFUSED SSH_KNOWN_HOSTS= DEPLOY_KNOWN_HOSTS_FILE="$tmp/kh-empty"
kh_case "variable empty, no file" REFUSED SSH_KNOWN_HOSTS= DEPLOY_KNOWN_HOSTS_FILE="$tmp/none"
kh_case "default: the committed infra/known_hosts" "$(cat "$REPO/infra/known_hosts")" SSH_KNOWN_HOSTS=
# shellcheck disable=SC2016 # the variables expand in the command's shell
if env DEPLOY_SSH_KEY=k SSH_KNOWN_HOSTS="x ssh-ed25519 A" "$HERE/with_deploy_key.sh" sh -c 'stat -c %a "$DEPLOY_KNOWN_HOSTS" "$DEPLOY_SSH_KEY_FILE"; [ -z "${DEPLOY_SSH_KEY:-}" ] && echo unset' >"$tmp/kh.modes" 2>/dev/null \
   && [ "$(paste -sd' ' "$tmp/kh.modes")" = "600 600 unset" ]; then ok "key and known hosts files 0600, DEPLOY_SSH_KEY unset for the command"
else bad "file modes / unset: $(paste -sd' ' "$tmp/kh.modes")"; fi

[ "$fails" -eq 0 ] || { echo "test_deploy: $fails check(s) failed"; exit 1; }
echo "test_deploy: all checks passed"
