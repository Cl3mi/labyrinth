#!/usr/bin/env bash
# plan_guard.sh <planfile | plan.json>: refuses a tofu plan that could hurt
# Stage 1, lose data or restart a prod VM implicitly. Every apply runs it on the
# saved plan first (`tofu plan -out=tfplan && plan_guard.sh tfplan && tofu apply
# tfplan`). A binary plan file is read with `tofu show -json` (from the directory
# of the configuration, with TF_VAR_state_passphrase set); a file ending in .json
# is read as that output directly.
#
# Exit 1, listing every finding, when the plan
#   - deletes or replaces (or forgets) any resource whose address is not in
#     ALLOW_DELETE (space- or comma-separated addresses);
#   - deletes, replaces or forgets a cloudstack_network or cloudstack_disk at all
#     (the network carries the public IP, the disks the data; no override);
#   - updates or replaces a prod VM unless its address is in ALLOW_PROD_VM (a
#     stop/start or a replacement interrupts running games or the database). A
#     prod VM is any cloudstack_instance with the index app-prod or db-prod (also
#     inside a module) or whose planned name before or after is team02-app-prod /
#     team02-db-prod (also after a rename of the resource);
#   - has a change with no action or an action other than no-op, read, create,
#     update, delete or forget;
#   - contains a resource type outside the expected set;
#   - contains a Stage 1 identifier anywhere (tools/stage1-ids.txt).
# Exit 0 with a summary otherwise; exit 2 if the plan cannot be read.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
plan=${1:?usage: plan_guard.sh <planfile | plan.json>}
ids_file=${STAGE1_IDS_FILE:-$REPO/tools/stage1-ids.txt}

[ -r "$plan" ] || { echo "plan_guard: cannot read $plan" >&2; exit 2; }
[ -r "$ids_file" ] || { echo "plan_guard: cannot read $ids_file" >&2; exit 2; }

tmp=$(mktemp)
trap 'rm -f "$tmp"' EXIT
case $plan in
  *.json) cp "$plan" "$tmp" ;;
  *)
    if ! type -t tofu >/dev/null; then
      # shellcheck source=/dev/null
      source "$REPO/tests/lib/tools.sh"
    fi
    tofu show -json -no-color "$plan" >"$tmp" || { echo "plan_guard: tofu show -json $plan failed" >&2; exit 2; }
    ;;
esac

python3 - "$tmp" "$ids_file" <<'EOF'
import json, os, re, sys

plan_path, ids_path = sys.argv[1], sys.argv[2]
raw = open(plan_path, encoding="utf-8").read()
try:
    plan = json.loads(raw)
except ValueError as e:
    print(f"plan_guard: not valid plan JSON: {e}", file=sys.stderr)
    sys.exit(2)
if not isinstance(plan, dict) or "format_version" not in plan:
    print("plan_guard: not a tofu plan JSON (no format_version)", file=sys.stderr)
    sys.exit(2)

ALLOWED_TYPES = {
    "cloudstack_network", "cloudstack_ipaddress", "cloudstack_instance", "cloudstack_disk",
    "cloudstack_firewall", "cloudstack_port_forward", "cloudstack_snapshot_policy", "terraform_data",
}
NEVER_DELETE = {"cloudstack_network", "cloudstack_disk"}
PROD_INDEXES = {"app-prod", "db-prod"}
PROD_NAME = re.compile(r"^team02-(app|db)-prod$")
KNOWN_ACTIONS = {"no-op", "read", "create", "update", "delete", "forget"}

def is_prod_vm(rc):
    if rc.get("type") != "cloudstack_instance":
        return False
    if rc.get("index") in PROD_INDEXES:
        return True
    change = rc.get("change", {})
    for side in ("before", "after"):
        values = change.get(side)
        if isinstance(values, dict) and PROD_NAME.match(str(values.get("name") or "")):
            return True
    return False

def allow_list(var):
    return {a for a in re.split(r"[\s,]+", os.environ.get(var, "")) if a}

allow_delete = allow_list("ALLOW_DELETE")
allow_prod = allow_list("ALLOW_PROD_VM")

findings, counts = [], {}
for rc in plan.get("resource_changes", []):
    addr, typ = rc.get("address", "?"), rc.get("type", "?")
    actions = rc.get("change", {}).get("actions", [])
    key = "replace" if "delete" in actions and "create" in actions else "+".join(actions) or "?"
    counts[key] = counts.get(key, 0) + 1
    removes = "delete" in actions or "forget" in actions
    if not actions or not set(actions) <= KNOWN_ACTIONS:
        findings.append(f"{addr}: unexpected actions {actions!r}")
    if typ not in ALLOWED_TYPES:
        findings.append(f"{addr}: resource type {typ} is not part of this configuration")
    if removes and typ in NEVER_DELETE:
        findings.append(f"{addr}: {key} of a {typ} is never allowed (data or the public IP would be lost)")
    elif removes and addr not in allow_delete:
        findings.append(f"{addr}: {key} needs ALLOW_DELETE='{addr}'")
    if is_prod_vm(rc) and ({"update", "delete", "forget"} & set(actions)) and addr not in allow_prod:
        findings.append(f"{addr}: {key} of a prod VM needs ALLOW_PROD_VM='{addr}'")

for line in open(ids_path, encoding="utf-8"):
    parts = line.split()
    if len(parts) >= 2 and not parts[0].startswith("#") and parts[1] in raw:
        findings.append(f"the plan contains the Stage 1 {parts[0]} identifier {parts[1]}")

summary = ", ".join(f"{n} {k}" for k, n in sorted(counts.items())) or "no changes"
if findings:
    for f in findings:
        print(f"plan_guard: REFUSED {f}")
    print(f"plan_guard: {len(findings)} finding(s); plan: {summary}")
    sys.exit(1)
print(f"plan_guard: OK; plan: {summary}")
EOF
