#!/usr/bin/env bash
# F-08: a hung game container. The autoscaler runs every 30 s from the hang
# (production values, MAX_INSTANCES=2) and restarts a container that has been
# unhealthy for UNHEALTHY_BEFORE_RESTART (60 s); ContainerUnhealthy must fire.
#   (a1) `docker pause`: recorded as it behaves. Compose reports the container as
#        "paused", which the autoscaler counts as not running: it plans
#        `up -d --no-deps`, which fails on a paused container, so it never heals.
#   (a2) SIGSTOP to the JVM (`docker kill --signal=STOP`): the container stays
#        "running" and turns unhealthy, like a hung JVM; the autoscaler restarts
#        it. Measured: seconds from the hang to the restart and to healthy.
#   (b)  ContainerUnhealthy has `for: 2m`, longer than the heal in (a2), so it is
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
  local label=$1 end=$((SECONDS + $2)) next=$SECONDS out h tick
  while [ "$SECONDS" -lt "$end" ]; do
    if [ "$SECONDS" -ge "$next" ]; then
      next=$((SECONDS + 30))
      # the decision time: `restart` itself waits up to the 30 s stop grace period
      tick=$(now)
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
  "(a) the autoscaler restarts $SVC < 90 s after the hang and it is healthy again; (b) ContainerUnhealthy fires and reaches the webhook sink while it stays hung"

echo "(a1) docker pause"
rm -rf "$STACK_ENV_DIR/autoscaler-state"
T_UNHEALTHY="" T_RESTART="" T_HEALTHY=""
t0=$(now)
docker pause "$(ct "$SVC")" >/dev/null
tick_until a1 65 never || true
say "(a1) unhealthy $(ago "$t0" "$T_UNHEALTHY"), restart planned: $(ago "$t0" "$T_RESTART")"
echo "  NOT MET (catalogue, docker pause): the autoscaler sees the paused container as stopped and its 'up -d' fails, so it never restarts it"
docker unpause "$(ct "$SVC")" >/dev/null
wait_health "$SVC" healthy 90 >/dev/null
faults_autoscaler_file

echo
echo "(a2) SIGSTOP to the JVM (the container stays running, like a hung JVM)"
rm -rf "$STACK_ENV_DIR/autoscaler-state"
T_UNHEALTHY="" T_RESTART="" T_HEALTHY=""
t0=$(now)
docker kill --signal=STOP "$(ct "$SVC")" >/dev/null
tick_until a2 240 healed || true
say "(a2) unhealthy $(ago "$t0" "$T_UNHEALTHY"), restart $(ago "$t0" "$T_RESTART"), healthy again $(ago "$t0" "$T_HEALTHY") after the hang"
rt=999
[ -z "$T_RESTART" ] || rt=$(secs "$t0" "$T_RESTART")
if lt "$rt" 90; then
  echo "  met (catalogue): restarted < 90 s (${rt}s)"
else
  echo "  NOT MET (catalogue): restart decided ${rt}s after the hang. The configuration bounds it: healthcheck ~15-20 s,"
  echo "  then the first tick that sees it unhealthy (up to 30 s), then UNHEALTHY_BEFORE_RESTART 60 s, which two 30 s ticks"
  echo "  later can miss by a fraction of a second, so the restart often comes one tick later still"
fi
criterion "(a2) the autoscaler restarted the hung $SVC" [ -n "$T_RESTART" ]
criterion "(a2) healthy again after the restart" [ -n "$T_HEALTHY" ]
faults_autoscaler_file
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
faults_verdict "restart after the hang: ${rt}s"
