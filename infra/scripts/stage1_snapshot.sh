#!/usr/bin/env bash
# stage1_snapshot.sh <label>: read-only snapshot of Stage 1 before and after every
# apply (I-05). Lists, with `cmk` (read-only list calls only), the Stage 1 VM (id,
# state, service offering, NIC addresses) and the firewall rules and port forwards
# of the Stage 1 IP, keeps only the fields that describe them (no timestamps, no
# job IDs), sorts them and writes
#   cloud-project/stufe2/evidence/<YYYY-MM-DD>_I-05-<label>.json
# Two snapshots around an apply must be identical (`diff before.json after.json`).
# The IDs come from tools/stage1-ids.txt (kept outside infra/).
#
#   stage1_snapshot.sh --normalize <vm.json> <firewall.json> <portforward.json>
# prints the normalised snapshot of saved cmk outputs (used by the test).
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
ids_file="$REPO/tools/stage1-ids.txt"

normalize() {
  python3 - "$@" <<'EOF'
import json, sys

def load(path, key):
    data = json.load(open(path, encoding="utf-8"))
    return data.get(key, []) if isinstance(data, dict) else []

vms = load(sys.argv[1], "virtualmachine")
rules = load(sys.argv[2], "firewallrule")
forwards = load(sys.argv[3], "portforwardingrule")

out = {
    "vm": sorted(({
        "id": v.get("id"), "name": v.get("name"), "state": v.get("state"),
        "serviceofferingname": v.get("serviceofferingname"),
        "nics": sorted(({"networkid": n.get("networkid"), "ipaddress": n.get("ipaddress")}
                        for n in v.get("nic", [])), key=lambda n: (n["networkid"] or "", n["ipaddress"] or "")),
    } for v in vms), key=lambda v: v["id"] or ""),
    "firewall_rules": sorted(({
        "id": r.get("id"), "protocol": r.get("protocol"), "startport": r.get("startport"),
        "endport": r.get("endport"), "cidrlist": ",".join(sorted((r.get("cidrlist") or "").split(","))),
        "state": r.get("state"),
    } for r in rules), key=lambda r: (str(r["startport"]), r["id"] or "")),
    "port_forwards": sorted(({
        "id": f.get("id"), "protocol": f.get("protocol"),
        "publicport": f.get("publicport"), "publicendport": f.get("publicendport"),
        "privateport": f.get("privateport"), "privateendport": f.get("privateendport"),
        "virtualmachineid": f.get("virtualmachineid"), "vmguestip": f.get("vmguestip"),
        "state": f.get("state"),
    } for f in forwards), key=lambda f: (str(f["publicport"]), f["id"] or "")),
}
json.dump(out, sys.stdout, indent=2, sort_keys=True)
print()
EOF
}

if [ "${1:-}" = --normalize ]; then
  shift
  [ $# -eq 3 ] || { echo "usage: stage1_snapshot.sh --normalize <vm.json> <firewall.json> <portforward.json>" >&2; exit 2; }
  normalize "$@"
  exit 0
fi

label=${1:?usage: stage1_snapshot.sh <label>}
case $label in *[!A-Za-z0-9_-]*) echo "label must be [A-Za-z0-9_-]+" >&2; exit 2 ;; esac
vm_id=$(awk '$1 == "vm" {print $2}' "$ids_file")
ip_id=$(awk '$1 == "ip" {print $2}' "$ids_file")
if [ -z "$vm_id" ] || [ -z "$ip_id" ]; then echo "vm or ip ID missing in $ids_file" >&2; exit 2; fi
type -P cmk >/dev/null || { echo "cmk (CloudMonkey) is not installed" >&2; exit 2; }

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
# list calls only; projectid=-1 includes project resources (Stage 1 lives in the
# team project, which a plain listall does not show)
cmk -o json list virtualmachines id="$vm_id" listall=true projectid=-1 >"$tmp/vm.json"
cmk -o json list firewallrules ipaddressid="$ip_id" listall=true projectid=-1 >"$tmp/fw.json"
cmk -o json list portforwardingrules ipaddressid="$ip_id" listall=true projectid=-1 >"$tmp/pf.json"
# an empty answer is valid JSON-less output in cmk; treat it as no entries
for f in vm fw pf; do [ -s "$tmp/$f.json" ] || echo '{}' >"$tmp/$f.json"; done

out="$REPO/cloud-project/stufe2/evidence/$(date -u +%F)_I-05-$label.json"
normalize "$tmp/vm.json" "$tmp/fw.json" "$tmp/pf.json" >"$tmp/out.json"
python3 -c 'import json,sys; d=json.load(open(sys.argv[1])); sys.exit(0 if d["vm"] else 1)' "$tmp/out.json" \
  || { echo "stage1_snapshot: the Stage 1 VM was not found (wrong profile or project?)" >&2; exit 1; }
mv "$tmp/out.json" "$out"
echo "$out"
