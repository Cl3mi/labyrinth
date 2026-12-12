#!/usr/bin/env bash
# snapshot_policy.sh: makes sure one data volume has its snapshot policy. Called by
# tofu (snapshots.tf, local-exec) with the values in the environment:
#   VOLUME_ID PROJECT_ID INTERVAL_TYPE (DAILY) SCHEDULE (MM:HH) TIMEZONE MAX_SNAPS
# The provider's cloudstack_snapshot_policy (0.7.0) has no project argument: it
# creates the policy but reads it back outside the project, finds nothing and
# fails the apply (first apply 12.12.). This script lists in the project (the
# create takes only the volume, which already belongs to it). A matching policy is left alone; otherwise createSnapshotPolicy sets it
# (CloudStack keeps one policy per volume and interval type, a create replaces it).
# CMK overrides the cmk binary (the test uses a stub).
set -euo pipefail

CMK=${CMK:-cmk}
: "${VOLUME_ID:?}" "${PROJECT_ID:?}" "${INTERVAL_TYPE:?}" "${SCHEDULE:?}" "${TIMEZONE:?}" "${MAX_SNAPS:?}"

current=$("$CMK" list snapshotpolicies volumeid="$VOLUME_ID" projectid="$PROJECT_ID")
if python3 - "$current" <<'EOF'
import json, os, sys
types = {"HOURLY": 0, "DAILY": 1, "WEEKLY": 2, "MONTHLY": 3}
want = (types[os.environ["INTERVAL_TYPE"]], os.environ["SCHEDULE"], os.environ["TIMEZONE"], int(os.environ["MAX_SNAPS"]))
data = json.loads(sys.argv[1] or "{}")
have = [(p.get("intervaltype"), p.get("schedule"), p.get("timezone"), p.get("maxsnaps"))
        for p in data.get("snapshotpolicy", [])]
sys.exit(0 if want in have else 1)
EOF
then
  echo "snapshot_policy: $VOLUME_ID: policy exists ($INTERVAL_TYPE $SCHEDULE $TIMEZONE, keep $MAX_SNAPS)"
  exit 0
fi
"$CMK" create snapshotpolicy volumeid="$VOLUME_ID" intervaltype="$INTERVAL_TYPE" \
  schedule="$SCHEDULE" timezone="$TIMEZONE" maxsnaps="$MAX_SNAPS" >/dev/null
echo "snapshot_policy: $VOLUME_ID: policy set ($INTERVAL_TYPE $SCHEDULE $TIMEZONE, keep $MAX_SNAPS)"
