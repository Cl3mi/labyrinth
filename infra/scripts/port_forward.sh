#!/usr/bin/env bash
# port_forward.sh: makes the port forwards of the Stage 2 IP exactly the wanted
# set. Called by tofu (portforward.tf, local-exec) with the values in the
# environment:
#   IP_ID       the Stage 2 source-NAT IP
#   PROJECT_ID  the team project
#   FORWARDS    JSON list of {protocol, public_port, public_end_port, private_port,
#               private_end_port, virtual_machine_id}; [] removes all (destroy)
# The provider's cloudstack_port_forward (0.7.0) looks the VMs up outside the
# project and finds none, so it cannot create a forward to a project VM (first
# apply 12.12.; upstream issue #355). Like managed = true there, a forward on this
# IP that is not wanted is deleted: the IP belongs to Stage 2 alone. Deletes run
# before creates, so a replaced VM's port is free again. The firewall is never
# opened here (openfirewall=false); firewall.tf does that.
# CMK overrides the cmk binary (the test uses a stub).
set -euo pipefail

CMK=${CMK:-cmk}
: "${IP_ID:?}" "${PROJECT_ID:?}" "${FORWARDS:?}"

current=$("$CMK" list portforwardingrules ipaddressid="$IP_ID" projectid="$PROJECT_ID")
# one line per action: "delete <id>" or "create <protocol> <pub> <pub_end> <priv> <priv_end> <vm>"
actions=$(python3 - "$current" <<'EOF'
import json, os, sys
def key(protocol, pub, pub_end, priv, priv_end, vm):
    return (protocol, int(pub), int(pub_end), int(priv), int(priv_end), vm)
want = [key(f["protocol"], f["public_port"], f["public_end_port"], f["private_port"], f["private_end_port"],
            f["virtual_machine_id"]) for f in json.loads(os.environ["FORWARDS"])]
have = {}
for r in json.loads(sys.argv[1] or "{}").get("portforwardingrule", []):
    have[r["id"]] = key(r["protocol"], r["publicport"], r.get("publicendport") or r["publicport"],
                        r["privateport"], r.get("privateendport") or r["privateport"], r["virtualmachineid"])
for rid, k in sorted(have.items()):
    if k not in want:
        print("delete", rid)
for k in want:
    if k not in have.values():
        print("create", *k)
EOF
)

while read -r action a b c d e f; do
  case $action in
    delete)
      "$CMK" delete portforwardingrule id="$a" >/dev/null
      echo "port_forward: deleted $a" ;;
    create)
      "$CMK" create portforwardingrule ipaddressid="$IP_ID" protocol="$a" publicport="$b" publicendport="$c" \
        privateport="$d" privateendport="$e" virtualmachineid="$f" openfirewall=false >/dev/null
      echo "port_forward: created $a $b-$c -> $f:$d-$e" ;;
  esac
done <<<"$actions"
echo "port_forward: $IP_ID in sync"
