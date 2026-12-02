#!/usr/bin/env bash
# tests/check.sh [unit|image|stack|full|faults|boot|remote <env> [--public]] [--only]
#
# Runs LEVEL and every chained level below it (unit, image, stack, full, faults),
# skipping levels without a file in tests/levels/. --only runs just LEVEL. Without
# LEVEL it runs up to the highest chained level that exists. boot and remote <env>
# are outside the chain and run only when named. Budgets: unit 4, image 5, stack 8,
# full 10, faults 60, boot 20, remote 3 minutes (over budget is a finding).
# Output: PASS|FAIL <name> <seconds>s per check; full log in tests/out/<RUN_ID>/check.log.
# On a failure tests/debug/collect.sh gathers debugging data and the folder is printed.
# Then the functions levels added to TEARDOWN run (e.g. removing test containers).
# On Ctrl-C or SIGTERM the same happens (collector only if a check had failed),
# then exit 130/143, so an interrupted run leaves no containers or env files.
# CHECK_LEVELS_DIR replaces tests/levels (used by the check.sh self-test).
# CHECK_FILTER=<extended regex> runs only the checks whose name matches (the CI
# jobs run named parts of a level, e.g. CHECK_FILTER='^python-').
# shellcheck source-path=SCRIPTDIR
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
source "$HERE/lib/common.sh"
source "$HERE/lib/tools.sh"

CHAIN=(unit image stack full faults)
only=0
level=""
export REMOTE_ENV="" REMOTE_PUBLIC=0

while [ $# -gt 0 ]; do
  case $1 in
    --only) only=1 ;;
    --public) REMOTE_PUBLIC=1 ;;
    remote)
      REMOTE_ENV=${2:?usage: check.sh remote <env> [--only]}
      level=remote
      shift
      ;;
    unit|image|stack|full|faults|boot) level=$1 ;;
    *) echo "unknown argument: $1" >&2; exit 2 ;;
  esac
  shift
done

LEVELS_DIR=${CHECK_LEVELS_DIR:-$HERE/levels}
level_file() { echo "$LEVELS_DIR/$1.sh"; }

if [ -z "$level" ]; then
  for l in "${CHAIN[@]}"; do [ -f "$(level_file "$l")" ] && level=$l; done
fi

levels=()
case $level in
  boot|remote) levels=("$level") ;;
  *)
    for l in "${CHAIN[@]}"; do
      if [ "$only" -eq 0 ] || [ "$l" = "$level" ]; then
        [ -f "$(level_file "$l")" ] && levels+=("$l")
      fi
      [ "$l" = "$level" ] && break
    done
    ;;
esac

if [ ${#levels[@]} -eq 0 ]; then
  echo "no level file for ${level:-any level} in ${LEVELS_DIR#"$REPO_ROOT"/}/" >&2
  exit 2
fi

teardown() {
  local t
  for t in "${TEARDOWN[@]}"; do "$t" >/dev/null 2>&1 || true; done
}

collect() {
  "$HERE/debug/collect.sh" "$OUT_DIR" || true
}

on_signal() {
  trap - INT TERM
  echo "interrupted"
  if [ -n "${CHECK_TMP:-}" ] && [ -f "$CHECK_TMP" ]; then
    { printf '=== INTERRUPTED %s\n' "$CHECK_NAME"; cat "$CHECK_TMP"; } >>"$OUT_DIR/check.log"
    rm -f "$CHECK_TMP"
  fi
  [ "$FAILED" -gt 0 ] && collect
  teardown
  exit "$1"
}
trap 'on_signal 130' INT
trap 'on_signal 143' TERM

for l in "${levels[@]}"; do
  [ -f "$(level_file "$l")" ] || { echo "no level file for $l" >&2; exit 2; }
  # shellcheck source=/dev/null
  source "$(level_file "$l")"
  "level_$l"
done

if [ "$FAILED" -gt 0 ]; then
  collect
  teardown
  echo "FAILED: $FAILED check(s)"
  echo "log:     ${OUT_DIR#"$REPO_ROOT"/}/check.log"
  echo "collect: ${OUT_DIR#"$REPO_ROOT"/}/collect"
  exit 1
fi
teardown
echo "ALL PASSED ($RUN_ID)"
