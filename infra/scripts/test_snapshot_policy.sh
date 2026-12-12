#!/usr/bin/env bash
# snapshot_policy.sh against a stub cmk (made-up IDs): a matching policy is left
# alone, a missing or different one is created, the list names the project, and
# a failing list call fails the script. The script itself is never run against the
# cloud here.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
script="$HERE/snapshot_policy.sh"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
fails=0
ok() { echo "ok   $1"; }
bad() { echo "FAIL $1"; fails=$((fails + 1)); }

# stub: logs its arguments, answers `list snapshotpolicies` with $tmp/list.json
cat >"$tmp/cmk" <<EOF
#!/usr/bin/env bash
echo "\$*" >>"$tmp/calls"
case "\$1 \$2" in
  "list snapshotpolicies") [ -f "$tmp/list-fails" ] && exit 1; cat "$tmp/list.json" ;;
  "create snapshotpolicy") echo '{"snapshotpolicy": {"id": "sp-new"}}' ;;
  *) exit 3 ;;
esac
EOF
chmod +x "$tmp/cmk"

run() {
  : >"$tmp/calls"
  CMK="$tmp/cmk" VOLUME_ID=vol-1 PROJECT_ID=proj-1 INTERVAL_TYPE=DAILY SCHEDULE=30:03 \
    TIMEZONE=Europe/Vienna MAX_SNAPS=7 "$script" >"$tmp/out" 2>&1
}

echo '{"count": 1, "snapshotpolicy": [{"id": "sp-1", "intervaltype": 1, "maxsnaps": 7, "schedule": "30:03",
  "timezone": "Europe/Vienna", "volumeid": "vol-1"}]}' >"$tmp/list.json"
if run && ! grep -q '^create' "$tmp/calls" && grep -q 'exists' "$tmp/out"; then ok "matching policy: no create"
else cat "$tmp/out" "$tmp/calls"; bad "matching policy: no create"; fi
if grep -q '^list snapshotpolicies volumeid=vol-1 projectid=proj-1' "$tmp/calls"; then ok "list names volume and project"
else cat "$tmp/calls"; bad "list names volume and project"; fi

echo '{}' >"$tmp/list.json"
if run && grep -q '^create snapshotpolicy volumeid=vol-1 intervaltype=DAILY schedule=30:03 timezone=Europe/Vienna maxsnaps=7' "$tmp/calls"
then ok "no policy: created in the project"
else cat "$tmp/out" "$tmp/calls"; bad "no policy: created in the project"; fi

echo '{"count": 1, "snapshotpolicy": [{"id": "sp-1", "intervaltype": 1, "maxsnaps": 3, "schedule": "00:01",
  "timezone": "UTC", "volumeid": "vol-1"}]}' >"$tmp/list.json"
if run && grep -q '^create snapshotpolicy' "$tmp/calls"; then ok "different daily policy: replaced"
else cat "$tmp/out" "$tmp/calls"; bad "different daily policy: replaced"; fi

touch "$tmp/list-fails"
if run; then bad "failing list call fails the script"; else ok "failing list call fails the script"; fi

[ "$fails" -eq 0 ] || { echo "$fails check(s) failed"; exit 1; }
