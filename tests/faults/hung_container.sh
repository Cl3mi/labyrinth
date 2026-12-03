#!/usr/bin/env bash
# F-08: a hung game container. The autoscaler runs every 30 s from the hang
# (production values, MAX_INSTANCES=2) and restarts a container that has been
# unhealthy for UNHEALTHY_BEFORE_RESTART (30 s); ContainerUnhealthy must fire.
#   (a1) `docker pause`: Compose reports the container as "paused"; the
#        autoscaler counts it as running and unhealthy and restarts it
#        (`compose restart` works on a paused container).
#   (a2) SIGSTOP to the JVM (`docker kill --signal=STOP`): the container stays
#        "running" and its healthcheck turns it unhealthy (~15-20 s), like a hung
#        JVM; the autoscaler restarts it.
#   Pass for both: the restart is decided < 90 s after the hang (worst case:
#   unhealthy after ~20 s, first tick that sees it up to 30 s later, the restart
#   30 s after that), and the container is healthy again afterwards (the stop
#   of a stopped JVM takes the 30 s grace period).
#   (b)  ContainerUnhealthy has `for: 2m`, longer than the heal in (a), so it is
#        checked with a container that stays hung: the autoscaler keeps reporting
#        but does not heal (UNHEALTHY_BEFORE_RESTART=3600).
#
#   tests/faults/hung_container.sh [game-2]
# shellcheck source-path=SCRIPTDIR disable=SC2119 # faults_verdict/autoscaler take optional args
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

SVC=${1:-game-2}
case $SVC in game-1 | game-2) ;; *) echo "usage: $0 [game-1|game-2]" >&2; exit 2 ;; esac
INST="local-${SVC#game-}"

# a stopped JVM stays "running" for Compose; SIGCONT and healthy again before the
# baseline (Compose's --wait fails on an unhealthy container)
fault_cleanup() {
  docker kill --signal=CONT "$(ct "$SVC")" >/dev/null 2>&1 || true
  wait_health "$SVC" healthy 60 >/dev/null 2>&1 || docker restart "$(ct "$SVC")" >/dev/null 2>&1 || true
}

# tick_until <label> <timeout s> <stop condition fn>: autoscaler every 30 s, health
# polled every second in between; sets T_UNHEALTHY, T_RESTART, T_HEALTHY.
tick_until() {
  local label=$1 end=$((SECONDS + $2)) next out h tick
  next=$(now)
  while [ "$SECONDS" -lt "$end" ]; do
    if ! lt "$(now)" "$next"; then
      # every 30.0 s from the first tick, like the systemd timer (bash's SECONDS
      # has whole-second steps); the decision time is the tick: `restart` itself
      # waits up to the 30 s stop grace period
      tick=$(now)
      next=$(awk -v n="$next" 'BEGIN { printf "%.3f", n + 30 }')
      out=$(autoscaler 2>&1 || true)
      printf '  [%s] %s tick: %s; %s %s/%s; ContainerUnhealthy %s\n' "$(date -u +%H:%M:%S)" "$label" \
        "$(tr '\n' ';' <<<"${out:-no action}" | cut -c1-200)" "$SVC" "$(state "$SVC")" "$(health "$SVC")" \
        "$(alert_state ContainerUnhealthy "instance=$INST")"
      if grep -q "^restart $SVC" <<<"$out" && [ -z "$T_RESTART" ]; then T_RESTART=$tick; fi
    fi
    h=$(health "$SVC")
    [ "$h" != unhealthy ] || [ -n "$T_UNHEALTHY" ] || T_UNHEALTHY=$(now)
    [ -z "$T_RESTART" ] || [ "$h" != healthy ] || [ -n "$T_HEALTHY" ] || T_HEALTHY=$(now)
    "$3" && return 0
    sleep 1
  done
  return 1
}
healed() { [ -n "$T_HEALTHY" ]; }
alert_firing() { [ "$(alert_state ContainerUnhealthy "instance=$INST")" = firing ]; }
never() { false; }
ago() { if [ -n "$2" ]; then echo "$(secs "$1" "$2")s"; else echo never; fi; }

faults_begin F-08 "hung container" \
  "(a1) docker pause and (a2) SIGSTOP: the autoscaler restarts $SVC < 90 s after the hang and it is healthy again; (b) ContainerUnhealthy fires and reaches the webhook sink while it stays hung"

# heal_case <label> <hang command...>: hang, autoscaler ticks until healthy again
# (240 s at most); prints and records the times; sets RT_<label>.
heal_case() {
  local label=$1 rt=999
  shift
  rm -rf "$STACK_ENV_DIR/autoscaler-state"
  T_UNHEALTHY="" T_RESTART="" T_HEALTHY=""
  t0=$(now)
  "$@"
  tick_until "$label" 240 healed || true
  say "($label) unhealthy $(ago "$t0" "$T_UNHEALTHY"), restart decided $(ago "$t0" "$T_RESTART"), healthy again $(ago "$t0" "$T_HEALTHY") after the hang"
  [ -z "$T_RESTART" ] || rt=$(secs "$t0" "$T_RESTART")
  criterion "($label) the autoscaler restarted the hung $SVC < 90 s after the hang (${rt}s)" lt "$rt" 90
  criterion "($label) healthy again after the restart" [ -n "$T_HEALTHY" ]
  printf -v "RT_$label" '%s' "$rt"
  # a paused or stopped container left over (heal failed) would block the next case
  [ "$(state "$SVC")" != paused ] || docker unpause "$(ct "$SVC")" >/dev/null
  docker kill --signal=CONT "$(ct "$SVC")" >/dev/null 2>&1 || true
  wait_health "$SVC" healthy 90 >/dev/null || docker restart "$(ct "$SVC")" >/dev/null
  wait_health "$SVC" healthy 90 >/dev/null || true
  faults_autoscaler_file
}

echo "(a1) docker pause"
heal_case a1 docker pause "$(ct "$SVC")"
echo
echo "(a2) SIGSTOP to the JVM (the container stays running, like a hung JVM)"
heal_case a2 docker kill --signal=STOP "$(ct "$SVC")"
# (b) must see its own alert, not the one of (a2) that is about to resolve
wait_alert ContainerUnhealthy none 120 "instance=$INST" >/dev/null || true

echo
echo "(b) SIGSTOP, the autoscaler reports but does not heal (UNHEALTHY_BEFORE_RESTART=3600)"
rm -rf "$STACK_ENV_DIR/autoscaler-state"
T_UNHEALTHY="" T_RESTART="" T_HEALTHY=""
t1=$(now)
docker kill --signal=STOP "$(ct "$SVC")" >/dev/null
if UNHEALTHY_BEFORE_RESTART=3600 tick_until b 300 alert_firing; then
  say "(b) ContainerUnhealthy firing $(secs "$t1" "$(now)")s after the hang"
  criterion "(b) ContainerUnhealthy fires" true
else
  criterion "(b) ContainerUnhealthy fires" false
fi
# 400 s: if (a2) already sent a notification of this alert group, the next one
# waits for Alertmanager's group_interval (5 m)
if ts=$(wait_sink ContainerUnhealthy "$t1" 400 "instance=$INST"); then
  say "(b) at the webhook sink $(secs "$t1" "$ts")s after the hang"
  criterion "(b) ContainerUnhealthy reached the webhook sink" true
else
  criterion "(b) ContainerUnhealthy reached the webhook sink" false
fi
docker kill --signal=CONT "$(ct "$SVC")" >/dev/null
# shellcheck disable=SC2154 # RT_a1, RT_a2: set by heal_case (printf -v)
faults_verdict "restart decided after the hang: docker pause ${RT_a1}s, SIGSTOP ${RT_a2}s"
