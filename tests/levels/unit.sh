#!/usr/bin/env bash
# Level unit: Maven build and tests, Python unit tests, alert rule tests and ops
# configuration checks, shell lint, infrastructure (tofu fmt/validate/test with
# the mock provider, plan guard fixtures, Stage 1 snapshot normalisation, the
# team user and host key scripts against stubs, no Stage 1 identifier under
# infra/ or deploy/).
# MANAGEMENT_API_URL points at a dead address so no test server registers in the
# shared lobby.

DEAD_LOBBY=http://127.0.0.1:9

unit_maven_contracts() {
  cd "$REPO_ROOT/Labyrinth.Contracts" || return
  mvn25 -B -q -DskipTests install
}

unit_maven_management_client() {
  cd "$REPO_ROOT/Labyrinth.ManagementClient" || return
  mvn25 -B -q -DskipTests install
}

unit_maven_server() {
  cd "$REPO_ROOT/Labyrinth.Server" || return
  MANAGEMENT_API_URL=$DEAD_LOBBY mvn25 -B -q test
}

# Runs unittest discovery in one directory (called through check).
unit_python() {
  cd "$REPO_ROOT" || return
  python3 -m unittest discover -s "$UNIT_PY_DIR"
}

unit_shellcheck() {
  cd "$REPO_ROOT" || return
  local files
  mapfile -t files < <(find tests deploy tools infra -name '*.sh' -not -path '*/.terraform/*' -not -path 'tests/out/*' | sort)
  shellcheck -x "${files[@]}"
  # the part of team_users.sh that runs on the VMs is a heredoc: checked on its own
  local remote="$REPO_ROOT/tests/out/shellcheck-team-users-remote.sh"
  mkdir -p "$REPO_ROOT/tests/out"
  { echo '#!/usr/bin/env bash'; echo "KEYS=''"
    sed -n "/^  cat <<'REMOTE'\$/,/^REMOTE\$/p" infra/scripts/team_users.sh | sed '1d;$d'; } >"$remote"
  [ "$(wc -l <"$remote")" -gt 50 ] || { echo "remote part of team_users.sh not found" >&2; rm -f "$remote"; return 1; }
  shellcheck "${remote#"$PWD"/}" || { rm -f "$remote"; return 1; }
  rm -f "$remote"
}

# Every alert rule against its promtool test (deploy/ops/prometheus/rules/tests).
unit_alert_rules() {
  cd "$REPO_ROOT/deploy/ops/prometheus/rules/tests" || return
  promtool test rules ./*_test.yml
}

# The ops configurations as the services read them. promtool check config also
# checks every rule file the configuration loads.
unit_ops_configs() {
  cd "$REPO_ROOT/deploy/ops" || return
  promtool check config prometheus/prometheus.yml
  promtool check rules prometheus/rules/*.yml
  amtool check-config alertmanager/alertmanager.yml
  python3 -m json.tool grafana/dashboards/overview.json >/dev/null
  python3 -m json.tool grafana/dashboards/slo.json >/dev/null
}

# OpenTofu: formatting, provider install without the state backend (no cloud or
# S3 contact; the provider comes from the registry or the plugin cache), validate,
# and the plan tests against the mock provider.
unit_tofu() {
  cd "$REPO_ROOT/infra" || return
  tofu fmt -check -recursive -no-color
  tofu init -backend=false -input=false -no-color >/dev/null
  tofu validate -no-color
  tofu test -no-color
}

unit_plan_guard() {
  "$REPO_ROOT/infra/scripts/test_plan_guard.sh"
}

unit_prepare_data() {
  "$REPO_ROOT/infra/cloud-init/test_prepare_data.sh"
}

unit_setup_order() {
  "$REPO_ROOT/infra/cloud-init/test_setup_order.sh"
}

unit_team_users() {
  "$REPO_ROOT/infra/scripts/test_team_users.sh"
}

unit_stage1_snapshot() {
  "$REPO_ROOT/infra/scripts/test_stage1_snapshot.sh"
}

unit_cloud_scripts() {
  "$REPO_ROOT/infra/scripts/test_port_forward.sh" && "$REPO_ROOT/infra/scripts/test_snapshot_policy.sh"
}

# No Stage 2 file may reference Stage 1 (ids from tools/stage1-ids.txt).
unit_stage1_ids() {
  cd "$REPO_ROOT" || return
  local pattern hits
  pattern=$(awk '!/^#/ && NF >= 2 {print $2}' tools/stage1-ids.txt | paste -sd'|' | sed 's/\./\\./g')
  [ -n "$pattern" ] || { echo "no identifiers in tools/stage1-ids.txt" >&2; return 1; }
  hits=$(grep -rEl --exclude-dir=.terraform --exclude-dir=__pycache__ "$pattern" infra deploy || true)
  expect_eq "files under infra/ and deploy/ with a Stage 1 identifier" "" "$hits"
}

# Compose: each VM's files with the env file deploy.sh renders for it (secrets
# replaced by placeholders, the test public address), `docker compose config`,
# then compose_audit.py on the same file sets. No container is started.
unit_compose() {
  local dir d vm roles e v files f args
  d="sha256:$(printf '%064d' 0)"
  dir=$(mktemp -d)
  # shellcheck disable=SC2064 # expand now
  trap "rm -rf '$dir'" RETURN
  test_envs_dir "$dir/envs"
  export DEPLOY_ENVS_DIR="$dir/envs"
  export DB_OWNER_PASSWORD=x DB_APP_PASSWORD=x DB_MONITOR_PASSWORD=x S3_ACCESS_KEY=x S3_SECRET_KEY=x
  export NTFY_TOPIC=x GRAFANA_ADMIN_USER=u GRAFANA_ADMIN_PASSWORD=x
  cd "$REPO_ROOT/deploy" || return
  for vm in app-staging:staging:app,db,agents:app:"app/compose.yml db/compose.yml db/compose.staging.yml" \
            app-prod:prod:app,agents:app:"app/compose.yml" \
            db-prod:prod:db,agents:db:"db/compose.yml" \
            ops:ops:ops,agents:ops:"ops/compose.yml"; do
    IFS=: read -r vm e roles v files <<<"$vm"
    python3 scripts/render_env.py "$e" "$roles" --vm "$v" --digest "$d" >"$dir/$vm.env"
    args=()
    for f in $files; do args+=(-f "$f"); done
    docker compose -p "s2t-cfg-$vm" --env-file "$dir/$vm.env" "${args[@]}" config -q
    docker compose -p "s2t-cfg-$vm" --env-file "$dir/$vm.env" -f agents/compose.yml config -q
    # shellcheck disable=SC2086 # a list of files
    python3 "$REPO_ROOT/tests/security/compose_audit.py" $files
    echo "compose $vm ok ($files + agents/compose.yml)"
  done
  python3 "$REPO_ROOT/tests/security/compose_audit.py" agents/compose.yml
}

unit_deploy_dry_run() {
  "$REPO_ROOT/deploy/scripts/test_deploy.sh"
}

unit_host_steps() {
  "$REPO_ROOT/deploy/scripts/test_host_steps.sh"
}

# GitHub workflows and Dependabot: actionlint (runner labels in
# .github/actionlint.yaml) and yamllint (.github/yamllint.yml).
unit_workflows() {
  cd "$REPO_ROOT" || return
  actionlint -color=false
  yamllint -c .github/yamllint.yml .github
}

level_unit() {
  check maven-contracts unit_maven_contracts
  check maven-management-client unit_maven_management_client
  check maven-server unit_maven_server
  local dir
  while IFS= read -r dir; do
    UNIT_PY_DIR=$dir check "python-${dir#./}" unit_python
  done < <(cd "$REPO_ROOT" && find . \( -name .git -o -name target -o -name node_modules -o -name out \) -prune \
             -o -name 'test_*.py' -printf '%h\n' | sort -u)
  check alert-rules unit_alert_rules
  check ops-configs unit_ops_configs
  check shellcheck unit_shellcheck
  check tofu unit_tofu
  check plan-guard unit_plan_guard
  check prepare-data unit_prepare_data
  check setup-order unit_setup_order
  check stage1-snapshot unit_stage1_snapshot
  check cloud-scripts unit_cloud_scripts
  check team-users unit_team_users
  check stage1-id-check unit_stage1_ids
  check compose unit_compose
  check deploy-dry-run unit_deploy_dry_run
  check host-steps unit_host_steps
  check workflows unit_workflows
}
