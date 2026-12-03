#!/usr/bin/env bash
# Shared helpers for tests/check.sh and the level files.

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
RUN_ID="${RUN_ID:-$(date -u +%Y%m%dT%H%M%SZ)}"
OUT_DIR="$REPO_ROOT/tests/out/$RUN_ID"
FAILED=0
# The running check's output file and name, for check.sh's signal handler.
# shellcheck disable=SC2034 # used by check.sh
CHECK_TMP="" CHECK_NAME=""
# Functions a level registers to clean up after the run (after the collector).
# shellcheck disable=SC2034 # used by check.sh and the level files
TEARDOWN=()

mkdir -p "$OUT_DIR"

# check <name> <function>: runs the function in a subshell with errexit, times it,
# prints "PASS|FAIL <name> <seconds>s" and appends its output to check.log.
# errexit is set inside the subshell; the subshell must not be the left side of
# `||` or `&&`, because bash then ignores errexit in it.
# CHECK_FILTER (an extended regex): only checks whose name matches run, the others
# are skipped silently (the CI jobs run named parts of a level this way).
check() {
  local name=$1 fn=$2 start rc=0 tmp
  if [ -n "${CHECK_FILTER:-}" ] && ! [[ $name =~ $CHECK_FILTER ]]; then return 0; fi
  tmp=$(mktemp)
  # shellcheck disable=SC2034 # read by check.sh's signal handler
  CHECK_TMP=$tmp CHECK_NAME=$name
  start=$SECONDS
  set +e
  (set -euo pipefail; "$fn") >"$tmp" 2>&1
  rc=$?
  set -e
  local secs=$((SECONDS - start)) status=PASS
  [ "$rc" -eq 0 ] || { status=FAIL; FAILED=$((FAILED + 1)); }
  {
    printf '=== %s %s %ss (exit %s)\n' "$status" "$name" "$secs" "$rc"
    cat "$tmp"
  } >>"$OUT_DIR/check.log"
  printf '%s %s %ss\n' "$status" "$name" "$secs"
  rm -f "$tmp"
  # shellcheck disable=SC2034 # read by check.sh's signal handler
  CHECK_TMP=""
}

# expect_eq <what> <expected> <actual>: fails with both values.
expect_eq() {
  if [ "$2" != "$3" ]; then
    printf 'expected %s = [%s], actual [%s]\n' "$1" "$2" "$3" >&2
    return 1
  fi
}

# shellcheck source-path=SCRIPTDIR source=test_envs.sh
source "$REPO_ROOT/tests/lib/test_envs.sh"
