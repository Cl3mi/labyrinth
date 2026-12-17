#!/usr/bin/env bash
# collect.sh: read-only. Prints the values that values.json still needs after
# 13.12. (R-05 first nightly prod backup, A-01 final availability, K-01 billed
# cost, RAM per VM). Nothing is changed in the cloud, nothing is written here:
# copy the numbers into values.json yourself and put the raw output into the
# evidence file named in INDEX.
#
#   set -a; . ~/.config/team02/env; set +a     # S3 and CloudStack keys
#   OPS_SSH="team02-ops" ./collect.sh          # ssh target of the ops VM (infra/README.md)
#
# A-01 is printed for two end times because "13.12. 20:00" is local time in the
# meeting brief: 19:00 UTC (= 20:00 Vienna) and 20:00 UTC. Use the one INDEX names.
set -euo pipefail

OPS_SSH=${OPS_SSH:-team02-ops}
PROJECT=cd9db827-32a4-4680-a337-da9002ed7888
S3=https://s3.cloud.dibse.at
GO_LIVE=2026-12-12T15:50:56Z

echo "== R-05: prod backups in s3://team02-backups/prod/"
out=$(aws --endpoint-url "$S3" s3 ls s3://team02-backups/prod/ 2>&1) || true
echo "${out:-  (no backup yet)}"

echo
echo "== K-01: quota statement since 11.12. (€ per resource type)"
cmk -o json quotaStatement projectid="$PROJECT" startdate=2026-12-11 enddate="$(date +%F)" | python3 -c '
import json, sys
st = json.load(sys.stdin)["statement"]
total = 0.0
for u in st.get("quotausage", []):
    q = float(u.get("quota") or 0)
    total += q
    if q:
        print("  %-22s %8.2f %s" % (u["name"], q, st.get("currency", "")))
print("  total %s..%s: %.2f" % (st.get("startdate", "")[:10], st.get("enddate", "")[:10], total))
'

echo
echo "== A-01 and RAM from Prometheus on ops"
# shellcheck disable=SC2086
ssh $OPS_SSH python3 - "$GO_LIVE" <<'EOF'
import json, sys, time, urllib.parse, urllib.request
from datetime import datetime, timezone
B = "http://127.0.0.1:9090/api/v1/query?"
def q(expr, t=None):
    p = {"query": expr}
    if t: p["time"] = t
    return json.load(urllib.request.urlopen(B + urllib.parse.urlencode(p)))["data"]["result"]
go = datetime.fromisoformat(sys.argv[1].replace("Z", "+00:00"))
now = datetime.now(timezone.utc)
for end in ("2026-12-13T19:00:00Z", "2026-12-13T20:00:00Z"):
    e = datetime.fromisoformat(end.replace("Z", "+00:00"))
    if e > now:
        print(f"  A-01 until {end}: not reached yet (interim, up to now:)")
        secs = int((now - go).total_seconds())
        for s in q(f'avg_over_time(labyrinth:joinable:bool{{env="prod"}}[{secs}s])'):
            print(f"    A-01 INTERIM {sys.argv[1]} .. now ({secs} s): {float(s['value'][1])*100:.2f} %  (not final)")
        continue
    secs = int((e - go).total_seconds())
    for s in q(f'avg_over_time(labyrinth:joinable:bool{{env="prod"}}[{secs}s])', end):
        print(f"  A-01 {sys.argv[1]} .. {end} ({secs} s): {float(s['value'][1])*100:.2f} %")
print("  RAM now (used / total MiB):")
used = {s["metric"]["instance"]: float(s["value"][1]) for s in q("(node_memory_MemTotal_bytes - node_memory_MemAvailable_bytes)/2^20")}
tot = {s["metric"]["instance"]: float(s["value"][1]) for s in q("node_memory_MemTotal_bytes/2^20")}
names = {"10.1.2.10": "ops", "10.1.2.20": "app-prod", "10.1.2.21": "db-prod", "10.1.2.30": "app-staging"}
for inst in sorted(used):
    print(f"    {names.get(inst.split(':')[0], inst):<12} {used[inst]:6.0f} / {tot.get(inst, 0):6.0f}")
EOF
