#!/usr/bin/env bash
# port_forward.sh against a stub cmk (made-up IDs): rules in sync are left alone, a
# missing one is created without opening the firewall, one that is not wanted
# (added by hand, or of a replaced VM) is deleted, an empty list deletes all, the
# list names the IP and the project, and a failing call fails the script. The
# script itself is never run against the cloud here.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
script="$HERE/port_forward.sh"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
fails=0
ok() { echo "ok   $1"; }
bad() { echo "FAIL $1"; fails=$((fails + 1)); }

# stub: logs its arguments, answers `list portforwardingrules` with $tmp/list.json
cat >"$tmp/cmk" <<EOF
#!/usr/bin/env bash
echo "\$*" >>"$tmp/calls"
case "\$1 \$2" in
  "list portforwardingrules") [ -f "$tmp/list-fails" ] && exit 1; cat "$tmp/list.json" ;;
  "create portforwardingrule"|"delete portforwardingrule") echo '{}' ;;
  *) exit 3 ;;
esac
EOF
chmod +x "$tmp/cmk"

WANT='[{"protocol": "tcp", "public_port": 22, "public_end_port": 22, "private_port": 22, "private_end_port": 22, "virtual_machine_id": "vm-ops"},
       {"protocol": "tcp", "public_port": 9182, "public_end_port": 9182, "private_port": 9182, "private_end_port": 9182, "virtual_machine_id": "vm-stg"}]'
run() {
  : >"$tmp/calls"
  CMK="$tmp/cmk" IP_ID=ip-1 PROJECT_ID=proj-1 FORWARDS="$1" "$script" >"$tmp/out" 2>&1
}
rule() { # id public private vm
  printf '{"id": "%s", "protocol": "tcp", "publicport": "%s", "publicendport": "%s", "privateport": "%s", "privateendport": "%s", "virtualmachineid": "%s"}' \
    "$1" "$2" "$2" "$3" "$3" "$4"
}

echo "{\"count\": 2, \"portforwardingrule\": [$(rule pf-1 22 22 vm-ops), $(rule pf-2 9182 9182 vm-stg)]}" >"$tmp/list.json"
if run "$WANT" && ! grep -qE '^(create|delete)' "$tmp/calls"; then ok "in sync: nothing created or deleted"
else cat "$tmp/out" "$tmp/calls"; bad "in sync: nothing created or deleted"; fi
if grep -q '^list portforwardingrules ipaddressid=ip-1 projectid=proj-1' "$tmp/calls"; then ok "list names IP and project"
else cat "$tmp/calls"; bad "list names IP and project"; fi

echo "{\"count\": 1, \"portforwardingrule\": [$(rule pf-1 22 22 vm-ops)]}" >"$tmp/list.json"
if run "$WANT" && grep -q '^create portforwardingrule ipaddressid=ip-1 protocol=tcp publicport=9182 publicendport=9182 privateport=9182 privateendport=9182 virtualmachineid=vm-stg openfirewall=false$' "$tmp/calls" \
   && [ "$(grep -c '^create' "$tmp/calls")" -eq 1 ] && ! grep -q '^delete' "$tmp/calls"
then ok "missing rule: created, firewall not opened"
else cat "$tmp/out" "$tmp/calls"; bad "missing rule: created, firewall not opened"; fi

echo "{\"count\": 3, \"portforwardingrule\": [$(rule pf-1 22 22 vm-ops), $(rule pf-2 9182 9182 vm-stg), $(rule pf-9 8080 8080 vm-ops)]}" >"$tmp/list.json"
if run "$WANT" && grep -q '^delete portforwardingrule id=pf-9$' "$tmp/calls" && [ "$(grep -c '^delete' "$tmp/calls")" -eq 1 ] \
   && ! grep -q '^create' "$tmp/calls"
then ok "unwanted rule: deleted"
else cat "$tmp/out" "$tmp/calls"; bad "unwanted rule: deleted"; fi

echo "{\"count\": 1, \"portforwardingrule\": [$(rule pf-2 9182 9182 vm-old)]}" >"$tmp/list.json"
if run "$WANT" && grep -q '^delete portforwardingrule id=pf-2$' "$tmp/calls" && grep -q 'publicport=9182 .*virtualmachineid=vm-stg' "$tmp/calls"
then ok "rule of a replaced VM: deleted and recreated"
else cat "$tmp/out" "$tmp/calls"; bad "rule of a replaced VM: deleted and recreated"; fi

echo "{\"count\": 2, \"portforwardingrule\": [$(rule pf-1 22 22 vm-ops), $(rule pf-2 9182 9182 vm-stg)]}" >"$tmp/list.json"
if run '[]' && [ "$(grep -c '^delete' "$tmp/calls")" -eq 2 ] && ! grep -q '^create' "$tmp/calls"; then ok "empty list (destroy): all deleted"
else cat "$tmp/out" "$tmp/calls"; bad "empty list (destroy): all deleted"; fi

touch "$tmp/list-fails"
if run "$WANT"; then bad "failing list call fails the script"; else ok "failing list call fails the script"; fi

[ "$fails" -eq 0 ] || { echo "$fails check(s) failed"; exit 1; }
