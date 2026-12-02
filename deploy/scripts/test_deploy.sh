#!/usr/bin/env bash
# test_deploy.sh: deploy.sh without any host (--dry-run). Checks the order of
# the steps per environment, that the autoscaler pause file is removed by the
# trap (also after a failure), that no rendered env file or secret is left or
# printed, and the refusals: a tag instead of a digest, the committed public_ip
# placeholder, a missing or empty secret, prod without deploy/db/backup/age.pub or
# with one that holds no age public key line.
# Prod runs from a copy of the needed repo parts with a test age.pub (the repo
# has none yet).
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

run staging "$digest" --no-drain --dry-run >"$tmp/staging.out" 2>&1 || { cat "$tmp/staging.out"; bad "staging dry run exits 0"; }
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
expect_refusal "committed public_ip placeholder" "public_ip of staging" \
  env TMPDIR="$tmp/t" "$HERE/deploy.sh" staging "$digest" --dry-run
expect_refusal "missing secret" "DB_MONITOR_PASSWORD" env -u DB_MONITOR_PASSWORD TMPDIR="$tmp/t" DEPLOY_ENVS_DIR="$tmp/envs" "$tmp/repo/deploy/scripts/deploy.sh" prod "$digest" --dry-run
expect_refusal "empty secret (undefined GitHub secret)" "DB_APP_PASSWORD" env DB_APP_PASSWORD= TMPDIR="$tmp/t" DEPLOY_ENVS_DIR="$tmp/envs" "$tmp/repo/deploy/scripts/deploy.sh" prod "$digest" --dry-run
expect_refusal "prod without age.pub" "age.pub is not committed" run prod "$digest" --dry-run
for badpub in "age1short0" "# public key: ${AGE_TEST_PUB}x" "AGE-SECRET-KEY-1" ""; do
  printf '%s\n' "$badpub" >"$tmp/repo/deploy/db/backup/age.pub"
  expect_refusal "prod with age.pub [$badpub]" "no age public key line" run_with_age prod "$digest" --dry-run
done
echo "$AGE_TEST_PUB" >"$tmp/repo/deploy/db/backup/age.pub"
if run_with_age prod "$digest" --dry-run >"$tmp/r.out" 2>&1; then ok "prod with a bare recipient line in age.pub"
else cat "$tmp/r.out"; bad "prod with a bare recipient line in age.pub"; fi
if grep -q 'WARNING: deploy/db/backup/age.pub' "$tmp/staging.out"; then ok "staging without age.pub: warning only"; else bad "staging without age.pub: warning"; fi
if [ -z "$(find "$tmp/t" -mindepth 1 -print -quit)" ]; then ok "no rendered file left after the refusals"; else bad "files left after a refusal"; fi

[ "$fails" -eq 0 ] || { echo "test_deploy: $fails check(s) failed"; exit 1; }
echo "test_deploy: all checks passed"
