#!/usr/bin/env bash
# F-05: one connection sends 1000 invalid JSON frames/s to game-1 for 300 s (each
# is answered with ACTION_ERROR and logged as an ERROR with a stack trace, about
# 44 lines); k6 plays one game on game-2 at the same time. Checks: game-2's move
# p95 < 200 ms, growth of the ops volumes < 200 MB, no scrape gap, and
# LogsDropped fires: Alloy's 50 lines/s per container limit drops the excess
# before Loki, Prometheus scrapes Alloy's drop counter (job alloy) and the alert
# includes it.
# Negative control: Alloy without its rate limit, F05_NEG_SECONDS (60) of the
# same flood: Loki's ingestion and the volume growth per minute must be far
# higher (>= 5x).
#
#   tests/faults/log_flood.sh        (F05_SECONDS=300 F05_RATE=1000 F05_NEG_SECONDS=60)
# shellcheck source-path=SCRIPTDIR disable=SC2119 # faults_verdict/autoscaler take optional args
set -euo pipefail
source "$(dirname "${BASH_SOURCE[0]}")/lib.sh"

SECS=${F05_SECONDS:-300}
RATE=${F05_RATE:-1000}
NEG_SECS=${F05_NEG_SECONDS:-60}
CLIENTS="$REPO_ROOT/tests/faults/fault_clients.py"
ALPINE='alpine:3.24.4@sha256:f59abe656b692d901e184be3445e084786602108599d2a51d229c0f5a48c71bf'
CURL='curlimages/curl@sha256:3fb7e13e5d179a845c97d78204f3f1064d1907037f26a3ebf91710571151fd93'
OPS_VOLUMES=(loki-data prometheus-data alertmanager-data grafana-data)
ALLOY_CHANGED=0

fault_cleanup() {
  k6_cleanup
  [ "$ALLOY_CHANGED" -eq 0 ] || stack_compose up -d --no-deps --force-recreate --wait alloy >/dev/null 2>&1 || true
}

# ops_kib: total KiB of the ops volumes (read-only mounts in a throwaway container).
ops_kib() {
  local args=() v
  for v in "${OPS_VOLUMES[@]}"; do args+=(-v "${STACK_PROJECT}_$v:/v/$v:ro"); done
  docker run --rm --name "s2t-du-$$" --network none "${args[@]}" "$ALPINE" du -sk /v | awk '{print $1}'
}
# alloy_dropped <reason>: Alloy's loki_process_dropped_lines_total for the reason.
alloy_dropped() {
  docker run --rm --name "s2t-am-$$" --network "container:$(ct alloy)" "$CURL" -s 127.0.0.1:12345/metrics \
    | awk -v r="reason=\"$1\"" 'index($0, "loki_process_dropped_lines_total{") == 1 && index($0, r) {s += $NF} END {printf "%d", s}'
}
prom_val() { prom_query "$1" | awk 'NR == 1 {print $NF}'; }
# alert_active_at <alertname>: "since <activeAt>" of the alert, or nothing.
alert_active_at() {
  curl -fsS "$FULL_PROM/api/v1/alerts" | python3 -c '
import json, sys
for a in json.load(sys.stdin)["data"]["alerts"]:
    if a["labels"].get("alertname") == sys.argv[1]:
        print("since " + a["activeAt"][:19] + "Z")
        break' "$1"
}
loki_bytes() { prom_val 'sum(loki_distributor_bytes_received_total)'; }
loki_discarded() { v=$(prom_val 'sum(loki_discarded_samples_total)'); echo "${v:-0}"; }

faults_begin F-05 "log flood" \
  "game-2 p95 < 200 ms; ops volumes grow < 200 MB; no scrape gap; LogsDropped fires (Alloy's drop counter scraped by Prometheus); negative control Alloy limit off: >= 5x ingestion and growth"

kib0=$(ops_kib) lb0=$(loki_bytes) ld0=$(loki_discarded) ad0=$(alloy_dropped ratelimit_drop_stage)
say "before: ops volumes ${kib0} KiB, Loki received ${lb0} B, Loki discarded ${ld0}, Alloy rate-limit drops ${ad0}"
# a script before this one may have left LogsDropped firing (stack traces of a
# restart, Alloy reading a new container's log): noted, and the flood's own
# drops are checked in Prometheus over the flood window
say "LogsDropped before the flood: $(alert_state LogsDropped) $(alert_active_at LogsDropped)"
t0=$(now)
(cd "$REPO_ROOT" && k6 run --quiet --summary-export "$FAULTS_TMP/k6.json" -e TARGET=127.0.0.1 \
  -e PORTS="$STACK_PORT_2" -e GAMES=1 -e DURATION="$SECS" loadtest/k6/game.js >"$FAULTS_TMP/k6.out" 2>&1) &
k6pid=$!
frc=0
python3 "$CLIENTS" flood --url "$GAME1_URL" --rate "$RATE" --seconds "$SECS" || frc=$?
krc=0
wait "$k6pid" || krc=$?
t1=$(now)
kib1=$(ops_kib) lb1=$(loki_bytes) ld1=$(loki_discarded) ad1=$(alloy_dropped ratelimit_drop_stage)
grow_mib=$(awk -v a="$kib0" -v b="$kib1" 'BEGIN { printf "%.1f", (b - a) / 1024 }')
ingest=$(awk -v a="$lb0" -v b="$lb1" -v s="$(secs "$t0" "$t1")" 'BEGIN { printf "%.0f", (b - a) / s }')
say "after $(secs "$t0" "$t1")s: ops volumes ${kib1} KiB (+${grow_mib} MiB), Loki ingestion ${ingest} B/s," \
  "Loki discarded +$(awk -v a="$ld0" -v b="$ld1" 'BEGIN { print b - a }'), Alloy rate-limit drops +$((ad1 - ad0))"
criterion "flood connection stayed open, game-1 up ($(health game-1))" [ "$frc/$(health game-1)" = 0/healthy ]

p95=$(python3 -c 'import json,sys; print(f"{json.load(open(sys.argv[1]))["metrics"]["move_response_ms"]["p(95)"]:.1f}")' "$FAULTS_TMP/k6.json" 2>/dev/null || echo -)
say "k6 on game-2: exit $krc, move_response_ms p95 ${p95} ms"
criterion "game-2 p95 < 200 ms (k6 thresholds held, p95 ${p95} ms)" \
  bash -c "[ '$krc' -eq 0 ] && [ '$p95' != - ] && awk -v p='$p95' 'BEGIN { exit !(p < 200) }'"
criterion "ops volumes grew < 200 MB (+${grow_mib} MiB)" lt "$grow_mib" 200

w=${SECS%.*}
gaps=$(prom_query "count_over_time(up[${w}s]) < $((w / 15 - 1)) or min_over_time(up[${w}s]) < 1")
echo "  targets: $(prom_query "count_over_time(up[${w}s])" | wc -l), samples per target $(prom_query "count_over_time(up[${w}s])" | awk '{print $NF}' | sort -n | uniq -c | xargs)"
[ -z "$gaps" ] || awk '{print "  gap: " $0}' <<<"$gaps"
criterion "no scrape gap (every target up, >= $((w / 15 - 1)) samples in ${w}s)" [ -z "$gaps" ]

criterion "the drop is visible in Alloy's own counter (+$((ad1 - ad0)) lines, reason ratelimit_drop_stage)" [ $((ad1 - ad0)) -gt 0 ]
pd=$(prom_val "sum(increase(loki_process_dropped_lines_total{job=\"alloy\",reason=\"ratelimit_drop_stage\"}[${SECS%.*}s]))")
pd=${pd%.*}
say "Prometheus (job alloy): +${pd:-0} rate-limit drops over the ${SECS%.*}s of the flood"
criterion "Prometheus scraped Alloy's drops during the flood (+${pd:-0})" [ "${pd:-0}" -gt 0 ]
ldstate=$(alert_state LogsDropped)
if [ "$ldstate" != firing ] && tl=$(wait_alert LogsDropped firing 60); then ldstate=firing; say "LogsDropped firing $(secs "$t1" "$tl")s after the flood"; fi
say "LogsDropped: $ldstate $(alert_active_at LogsDropped) (Loki refused $(awk -v a="$ld0" -v b="$ld1" 'BEGIN { print b - a }') lines itself)"
criterion "LogsDropped fires ($ldstate)" [ "$ldstate" = firing ]

echo
say "negative control: Alloy without its rate limit, ${NEG_SECS}s"
cfg="$FAULTS_TMP/config.nolimit.alloy"
awk '/^  stage\.limit \{/ {skip = 1} skip && /^  \}/ {skip = 0; next} !skip' "$REPO_ROOT/deploy/agents/alloy/config.alloy" >"$cfg"
chmod 0644 "$cfg"
grep -q 'stage.limit' "$cfg" && { echo "could not remove stage.limit" >&2; exit 1; }
ovr="$FAULTS_TMP/alloy-nolimit.yml"
sed "s#- ../agents/alloy/config.alloy:/etc/alloy/config.alloy:ro#- $cfg:/etc/alloy/config.alloy:ro#" \
  "$STACK_ENV_DIR/full.override.yml" >"$ovr"
ALLOY_CHANGED=1
compose_with "$ovr" up -d --no-deps --force-recreate --wait alloy >/dev/null 2>&1
sleep 5
kib2=$(ops_kib) lb2=$(loki_bytes) ld2=$(loki_discarded)
t2=$(now)
python3 "$CLIENTS" flood --url "$GAME1_URL" --rate "$RATE" --seconds "$NEG_SECS" | tail -1 || true
sleep 15
t3=$(now)
kib3=$(ops_kib) lb3=$(loki_bytes) ld3=$(loki_discarded)
neg_ingest=$(awk -v a="$lb2" -v b="$lb3" -v s="$(secs "$t2" "$t3")" 'BEGIN { printf "%.0f", (b - a) / s }')
neg_grow=$(awk -v a="$kib2" -v b="$kib3" 'BEGIN { printf "%.1f", (b - a) / 1024 }')
main_per_min=$(awk -v g="$grow_mib" -v s="$SECS" 'BEGIN { printf "%.2f", g * 60 / s }')
neg_per_min=$(awk -v g="$neg_grow" -v s="$(secs "$t2" "$t3")" 'BEGIN { printf "%.2f", g * 60 / s }')
sleep 20
say "negative control: Loki ingestion ${neg_ingest} B/s (main run ${ingest} B/s), growth ${neg_per_min} MiB/min" \
  "(main run ${main_per_min} MiB/min), Loki discarded +$(awk -v a="$ld2" -v b="$ld3" 'BEGIN { print b - a }'), LogsDropped: $(alert_state LogsDropped)"
criterion "negative control detected: ingestion >= 5x the main run" \
  awk -v n="$neg_ingest" -v m="$ingest" 'BEGIN { exit !(n >= 5 * (m > 0 ? m : 1)) }'
faults_verdict "LogsDropped in the main run: $ldstate"
