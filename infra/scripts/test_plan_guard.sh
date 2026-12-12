#!/usr/bin/env bash
# Exit codes of plan_guard.sh on the fixture plans in fixtures/ (plan JSON as
# `tofu show -json` prints it). plan_touches_stage1_id.json carries the placeholder
# @STAGE1_IP_ID@, replaced here by the Stage 1 IP ID from tools/stage1-ids.txt, so
# no file under infra/ contains a Stage 1 ID.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
guard="$HERE/plan_guard.sh"
fx="$HERE/fixtures"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
fails=0

ip_id=$(awk '$1 == "ip" {print $2}' "$REPO/tools/stage1-ids.txt")
[ -n "$ip_id" ] || { echo "no ip line in tools/stage1-ids.txt" >&2; exit 1; }
sed "s/@STAGE1_IP_ID@/$ip_id/" "$fx/plan_touches_stage1_id.json" >"$tmp/plan_touches_stage1_id.json"

# expect <exit code> <description> <plan json> [VAR=value...]
expect() {
  local want=$1 what=$2 plan=$3 rc=0
  shift 3
  env "$@" "$guard" "$plan" >"$tmp/out" 2>&1 || rc=$?
  if [ "$rc" = "$want" ]; then
    echo "ok   $what: exit $rc"
  else
    echo "FAIL $what: expected exit $want, actual $rc"
    sed 's/^/     /' "$tmp/out"
    fails=$((fails + 1))
  fi
}

expect 0 "plan_ok (creates, updates of the rules)" "$fx/plan_ok.json"
expect 1 "plan_deletes_network" "$fx/plan_deletes_network.json"
expect 1 "plan_deletes_network even with ALLOW_DELETE" "$fx/plan_deletes_network.json" ALLOW_DELETE=cloudstack_network.s2
expect 1 "plan_touches_stage1_id" "$tmp/plan_touches_stage1_id.json"
expect 1 "plan_updates_prod_vm" "$fx/plan_updates_prod_vm.json"
expect 0 "plan_updates_prod_vm with ALLOW_PROD_VM" "$fx/plan_updates_prod_vm.json" 'ALLOW_PROD_VM=cloudstack_instance.vm["app-prod"]'
expect 1 "plan_updates_prod_vm with ALLOW_PROD_VM for the other VM" "$fx/plan_updates_prod_vm.json" 'ALLOW_PROD_VM=cloudstack_instance.vm["db-prod"]'
expect 1 "plan_unknown_type" "$fx/plan_unknown_type.json"
expect 1 "plan_module_prod_vm (module.x...vm[\"db-prod\"] update)" "$fx/plan_module_prod_vm.json"
expect 1 "plan_renamed_prod_vm (other address, name team02-db-prod)" "$fx/plan_renamed_prod_vm.json"
expect 0 "plan_renamed_prod_vm with ALLOW_PROD_VM for its address" "$fx/plan_renamed_prod_vm.json" ALLOW_PROD_VM=cloudstack_instance.db
expect 1 "plan_empty_actions" "$fx/plan_empty_actions.json"
expect 1 "plan_unknown_action (move)" "$fx/plan_unknown_action.json"

# a replaced staging VM: refused, allowed by address; a disk replacement never
python3 - "$fx/plan_ok.json" "$tmp" <<'EOF'
import json, sys
src, out = sys.argv[1], sys.argv[2]
def variant(name, address, actions):
    p = json.load(open(src))
    for c in p["resource_changes"]:
        if c["address"] == address:
            c["change"]["actions"] = actions
    json.dump(p, open(f"{out}/{name}.json", "w"))
variant("replace_staging", 'cloudstack_instance.vm["app-staging"]', ["delete", "create"])
variant("replace_disk", 'cloudstack_disk.data["app-staging"]', ["delete", "create"])
variant("forget_disk", 'cloudstack_disk.data["ops"]', ["forget"])
variant("replace_prod", 'cloudstack_instance.vm["app-prod"]', ["delete", "create"])
EOF
expect 1 "replace app-staging without ALLOW_DELETE" "$tmp/replace_staging.json"
expect 0 "replace app-staging with ALLOW_DELETE" "$tmp/replace_staging.json" 'ALLOW_DELETE=cloudstack_instance.vm["app-staging"]'
expect 1 "replace a data disk with ALLOW_DELETE" "$tmp/replace_disk.json" 'ALLOW_DELETE=cloudstack_disk.data["app-staging"]'
expect 1 "forget a data disk" "$tmp/forget_disk.json"
expect 1 "replace app-prod with ALLOW_DELETE only" "$tmp/replace_prod.json" 'ALLOW_DELETE=cloudstack_instance.vm["app-prod"]'
expect 0 "replace app-prod with ALLOW_DELETE and ALLOW_PROD_VM" "$tmp/replace_prod.json" \
  'ALLOW_DELETE=cloudstack_instance.vm["app-prod"]' 'ALLOW_PROD_VM=cloudstack_instance.vm["app-prod"]'
echo '{"format_version":"1.2"' >"$tmp/broken.json"
expect 2 "unreadable plan JSON" "$tmp/broken.json"

[ "$fails" -eq 0 ] || { echo "$fails failed"; exit 1; }
echo "all plan_guard cases passed"
