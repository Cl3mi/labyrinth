#!/usr/bin/env bash
# Normalisation of stage1_snapshot.sh on hand-made cmk outputs (made-up IDs): the
# same resources in another order and with other volatile fields (job IDs, tags,
# timestamps) give byte-identical snapshots; a changed rule gives a different one.
# The script itself is never run against the cloud here.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
snap="$HERE/stage1_snapshot.sh"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

cat >"$tmp/vm1.json" <<'J'
{"count": 1, "virtualmachine": [{"id": "vm-1", "name": "game", "state": "Running", "serviceofferingname": "s2.2c4g",
  "created": "2026-01-01T00:00:00+0100", "jobid": "j1",
  "nic": [{"networkid": "net-b", "ipaddress": "10.1.0.5"}, {"networkid": "net-a", "ipaddress": "10.1.0.4"}]}]}
J
cat >"$tmp/fw1.json" <<'J'
{"count": 2, "firewallrule": [
  {"id": "fw-2", "protocol": "tcp", "startport": 8082, "endport": 8091, "cidrlist": "10.98.0.0/16", "state": "Active", "tags": []},
  {"id": "fw-1", "protocol": "tcp", "startport": 22, "endport": 22, "cidrlist": "10.98.0.0/16,172.16.0.0/16", "state": "Active"}]}
J
cat >"$tmp/pf1.json" <<'J'
{"count": 1, "portforwardingrule": [{"id": "pf-1", "protocol": "tcp", "publicport": "22", "publicendport": "22",
  "privateport": "22", "privateendport": "22", "virtualmachineid": "vm-1", "vmguestip": "10.1.0.4", "state": "Active", "fordisplay": true}]}
J
# same content, other order, other volatile fields
cat >"$tmp/vm2.json" <<'J'
{"virtualmachine": [{"jobid": "j2", "created": "2026-02-02T00:00:00+0100", "state": "Running", "serviceofferingname": "s2.2c4g",
  "nic": [{"ipaddress": "10.1.0.4", "networkid": "net-a"}, {"ipaddress": "10.1.0.5", "networkid": "net-b"}], "name": "game", "id": "vm-1"}], "count": 1}
J
cat >"$tmp/fw2.json" <<'J'
{"firewallrule": [
  {"id": "fw-1", "protocol": "tcp", "startport": 22, "endport": 22, "cidrlist": "172.16.0.0/16,10.98.0.0/16", "state": "Active"},
  {"id": "fw-2", "protocol": "tcp", "startport": 8082, "endport": 8091, "cidrlist": "10.98.0.0/16", "state": "Active", "tags": [{"key": "x"}]}]}
J
cp "$tmp/pf1.json" "$tmp/pf2.json"
sed 's/"cidrlist": "10.98.0.0\/16", "state": "Active", "tags": \[\]/"cidrlist": "0.0.0.0\/0", "state": "Active"/' "$tmp/fw1.json" >"$tmp/fw3.json"

"$snap" --normalize "$tmp/vm1.json" "$tmp/fw1.json" "$tmp/pf1.json" >"$tmp/a"
"$snap" --normalize "$tmp/vm2.json" "$tmp/fw2.json" "$tmp/pf2.json" >"$tmp/b"
"$snap" --normalize "$tmp/vm1.json" "$tmp/fw3.json" "$tmp/pf1.json" >"$tmp/c"
"$snap" --normalize "$tmp/vm1.json" <(echo '{}') "$tmp/pf1.json" >"$tmp/d"

diff "$tmp/a" "$tmp/b" || { echo "FAIL: reordered input with other volatile fields gave a different snapshot"; exit 1; }
echo "ok   same resources, other order and volatile fields: identical"
if diff -q "$tmp/a" "$tmp/c" >/dev/null; then echo "FAIL: a changed firewall CIDR was not detected"; exit 1; fi
echo "ok   changed firewall CIDR: different"
grep -q '"jobid"\|"created"\|"tags"' "$tmp/a" && { echo "FAIL: volatile fields kept"; exit 1; }
echo "ok   no volatile fields"
[ "$(python3 -c 'import json,sys; d=json.load(open(sys.argv[1])); print([r["startport"] for r in d["firewall_rules"]], [n["networkid"] for n in d["vm"][0]["nics"]])' "$tmp/a")" = "[22, 8082] ['net-a', 'net-b']" ] \
  || { echo "FAIL: not sorted"; cat "$tmp/a"; exit 1; }
echo "ok   sorted"
[ "$(python3 -c 'import json,sys; print(len(json.load(open(sys.argv[1]))["firewall_rules"]))' "$tmp/d")" = 0 ] \
  || { echo "FAIL: empty cmk answer not handled"; exit 1; }
echo "ok   empty cmk answer: no rules"
echo "all stage1_snapshot normalisation cases passed"
