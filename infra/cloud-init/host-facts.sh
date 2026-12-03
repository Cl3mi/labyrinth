#!/usr/bin/env bash
# team02-host-facts: prints the host settings that only root can read, for the
# deploy's host audit (tests/security/host_audit.sh). The deploy user may run
# exactly this command, without arguments (sudoers drop-in
# /etc/sudoers.d/team02-deploy). Read-only; nothing confidential in the output:
# the effective SSH configuration (`sshd -T`) and the ufw state and rules.
set -euo pipefail
PATH=/usr/sbin:/usr/bin:/sbin:/bin

[ $# -eq 0 ] || { echo "team02-host-facts: takes no arguments" >&2; exit 1; }

echo "== sshd"
sshd -T
echo "== ufw"
ufw status verbose | grep -E '^(Status|Default):'
ufw show added | grep '^ufw ' || true
