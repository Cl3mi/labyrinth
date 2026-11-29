#!/usr/bin/env bash
# tests/check.sh [unit|image|stack|full|faults|boot|remote <env>] [--only]
#
# Runs LEVEL and every chained level below it (unit, image, stack, full, faults),
# skipping levels without a file in tests/levels/. --only runs just LEVEL. Without
# LEVEL it runs up to the highest chained level that exists. boot and remote <env>
# are outside the chain and run only when named.
# Output: PASS|FAIL <name> <seconds>s per check; full log in tests/out/<RUN_ID>/check.log.
# On a failure tests/debug/collect.sh gathers debugging data and the folder is printed.
# Then the functions levels added to TEARDOWN run (e.g. removing test containers).
# shellcheck source-path=SCRIPTDIR
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
source "$HERE/lib/common.sh"
source "$HERE/lib/tools.sh"

CHAIN=(unit image stack full faults)
only=0
level=""
export REMOTE_ENV=""

while [ $# -gt 0 ]; do
  case $1 in
    --only) only=1 ;;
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

level_file() { echo "$HERE/levels/$1.sh"; }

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
  echo "no level file for ${level:-any level} in tests/levels/" >&2
  exit 2
fi

for l in "${levels[@]}"; do
  [ -f "$(level_file "$l")" ] || { echo "no level file for $l" >&2; exit 2; }
  # shellcheck source=/dev/null
  source "$(level_file "$l")"
  "level_$l"
done

teardown() {
  local t
  for t in "${TEARDOWN[@]}"; do "$t" >/dev/null 2>&1 || true; done
}

if [ "$FAILED" -gt 0 ]; then
  "$HERE/debug/collect.sh" "$OUT_DIR" || true
  teardown
  echo "FAILED: $FAILED check(s)"
  echo "log:     ${OUT_DIR#"$REPO_ROOT"/}/check.log"
  echo "collect: ${OUT_DIR#"$REPO_ROOT"/}/collect"
  exit 1
fi
teardown
echo "ALL PASSED ($RUN_ID)"
