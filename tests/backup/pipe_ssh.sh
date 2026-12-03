#!/usr/bin/env bash
# Stand-in for ssh in the restore tests: pipe_ssh.sh [-o opt]... <host> <command> runs the
# command locally with this process's stdin (the decrypted dump), as
# `ssh <host> <command>` would on the DB host. Records each call in
# $PIPE_SSH_CALLS, so a test can tell whether the restore was invoked.
set -euo pipefail
while [ "${1:-}" = -o ]; do shift 2; done
[ $# -eq 2 ] || { echo "pipe_ssh.sh: expected <host> <command>, got $# arguments" >&2; exit 2; }
[ -z "${PIPE_SSH_CALLS:-}" ] || printf '%s\n' "$1" >>"$PIPE_SSH_CALLS"
exec bash -c "$2"
