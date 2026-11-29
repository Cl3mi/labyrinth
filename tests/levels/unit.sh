#!/usr/bin/env bash
# Level unit: Maven build and tests, Python unit tests, alert rule tests and ops
# configuration checks, shell lint.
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
  mapfile -t files < <(find tests deploy tools -name '*.sh' -not -path 'tests/out/*' | sort)
  shellcheck -x "${files[@]}"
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
}
