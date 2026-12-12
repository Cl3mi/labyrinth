#!/usr/bin/env bash
# Two first-boot invariants the first cloud apply (12.12.) broke, checked on the
# files as written (the boot level runs them for real):
#   - setup.sh creates /run/sshd before `sshd -t`: with Ubuntu 24.04's socket-
#     activated sshd the directory exists only after a first connection, and
#     `sshd -t` without it fails ("Missing privilege separation directory"), which
#     aborted the setup on both VMs before the data volume and Docker;
#   - a runcmd with more than one entry starts with `set -e`: cloud-init runs the
#     entries as one shell script, so otherwise only the last entry's exit status
#     counts and a failed setup reads as "done" (ops on 12.12.).
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
fails=0
ok() { echo "ok   $1"; }
bad() { echo "FAIL $1"; fails=$((fails + 1)); }

mk=$(grep -nE '^[[:space:]]*(install -d|mkdir -p)[^#]*/run/sshd' "$HERE/setup.sh" | head -1 | cut -d: -f1 || true)
t=$(grep -nE '^[[:space:]]*sshd -t' "$HERE/setup.sh" | head -1 | cut -d: -f1 || true)
if [ -n "$mk" ] && [ -n "$t" ] && [ "$mk" -lt "$t" ]; then ok "setup.sh: /run/sshd created (line $mk) before sshd -t (line $t)"
else bad "setup.sh: /run/sshd must be created before sshd -t (mkdir line '${mk:-none}', sshd -t line '${t:-none}')"; fi

for f in "$HERE"/*.yaml.tftpl; do
  name=$(basename "$f")
  # entries of the runcmd list: lines "  - ..." up to the next top-level key
  entries=$(awk '/^runcmd:/ {on=1; next} on && /^[^[:space:]-]/ {on=0} on && /^[[:space:]]*- / {print}' "$f")
  n=$(grep -c . <<<"$entries" || true)
  first=$(head -1 <<<"$entries" | sed -E 's/^[[:space:]]*- //')
  if [ "$n" -le 1 ] || [ "$first" = "set -e" ]; then ok "$name: runcmd ($n entries) stops at the first failure"
  else bad "$name: runcmd has $n entries but does not start with 'set -e' (first: $first)"; fi
done

[ "$fails" -eq 0 ] || { echo "$fails check(s) failed"; exit 1; }
