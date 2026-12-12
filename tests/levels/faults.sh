#!/usr/bin/env bash
# Level faults: the fault scripts of tests/faults/ against the stack of level full
# (Compose project s2t-stack), one check per script, one after another. Each
# script writes its evidence file (cloud-project/stufe2/evidence/<date>_<ID>.txt,
# EVIDENCE_DIR overrides it), runs its negative control and puts the stack back
# into its baseline before the next one starts. Order: the checks that need
# Alloy's view of the original containers first, the ones that recreate
# containers later, the ten-container memory check last (heaviest on the host).
#
# Durations as the fault catalogue fixes them (F-05 300 s flood, F-07 600 s
# observation); the level takes about 50 min, its budget is 60 min (it runs
# before releases, not on every change). Shorter runs for a quick local loop:
# F05_SECONDS, F07_SECONDS, F01_RUNS, F03_OBSERVE, M01_SECONDS (see each script).
# Without level full before it (--only), it brings the stack up itself.
# shellcheck source-path=SCRIPTDIR

if ! declare -F full_up >/dev/null; then
  # shellcheck source=full.sh
  source "$LEVELS_DIR/full.sh"
fi
FAULTS_DIR="$REPO_ROOT/tests/faults"

faults_stack_up() {
  full_stack_up
  full_up
  wait_for 120 "every target up" _full_targets_up
}

_fault() { STACK_ENV_DIR=$STACK_ENV_DIR RUN_ID=$RUN_ID "$FAULTS_DIR/$1" "${@:2}"; }
faults_e2e() { _fault e2e_game.sh; }
faults_g01() { _fault log_privacy.sh; }
faults_f12() { _fault lobby_restart.sh game-1; }
faults_f01() { _fault kill_container.sh game-1; }
faults_f06() { _fault kill_container.sh --stale-snapshot game-1; }
faults_f02() { _fault db_down_midgame.sh; }
faults_f03() { _fault db_down_at_start.sh; }
faults_f04() { _fault lobby_unreachable.sh down; }
faults_f04b() { _fault lobby_unreachable.sh hang; }
faults_f05() { _fault log_flood.sh; }
faults_f07() { _fault lobby_spoof.sh; }
faults_f08() { _fault hung_container.sh game-2; }
faults_o01() { _fault instance_down.sh game-2; }
faults_m01() { _fault ten_instances.sh; }

level_faults() {
  if [ -z "$STACK_ENV_DIR" ]; then
    STACK_ENV_DIR=$(mktemp -d)
    TEARDOWN+=(stack_teardown)
    STACK_EXTRA_FILES=("$STACK_ENV_DIR/full.override.yml")
    check faults-stack-up faults_stack_up
  fi
  check faults-e2e-01-game faults_e2e
  check faults-g-01-loki-no-names faults_g01
  # before anything hangs game-2: an earlier GameInstanceDown for local-2 would
  # hold back this notification for Alertmanager's group_interval (5 m)
  check faults-o-01-o-02-instance-down faults_o01
  check faults-f-12-lobby-restart faults_f12
  check faults-f-01-kill-mid-game faults_f01
  check faults-f-06-stale-snapshot faults_f06
  check faults-f-02-db-down-mid-game faults_f02
  check faults-f-03-db-down-at-start faults_f03
  check faults-f-04-lobby-down faults_f04
  check faults-f-04b-lobby-hangs faults_f04b
  check faults-f-05-log-flood faults_f05
  check faults-f-07-lobby-spoof faults_f07
  check faults-f-08-hung-container faults_f08
  check faults-m-01-ten-instances faults_m01
}
