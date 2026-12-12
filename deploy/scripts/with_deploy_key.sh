#!/usr/bin/env bash
# with_deploy_key.sh <command...>: runs the command with the environment's deploy
# key and known hosts as files (deploy/scripts/ssh_lib.sh), for the self-hosted
# pipeline jobs:
#   DEPLOY_SSH_KEY   private key (GitHub environment secret)
#   SSH_KNOWN_HOSTS  "<vm name> <key type> <key>" lines (GitHub environment
#                    variable, optional): used when set and not empty, otherwise
#                    the committed infra/known_hosts (same format; written by
#                    infra/scripts/collect_host_keys.sh). Neither with an entry:
#                    refused, host keys are always checked.
#   DEPLOY_KNOWN_HOSTS_FILE  replaces infra/known_hosts (tests only)
# Both files are 0600 in a private temporary directory, removed when the command
# ends, also on failure. The key never reaches a command line or the log.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
kh_file=${DEPLOY_KNOWN_HOSTS_FILE:-$REPO/infra/known_hosts}

: "${DEPLOY_SSH_KEY:?DEPLOY_SSH_KEY is not set (environment secret)}"
[ $# -gt 0 ] || { echo "usage: with_deploy_key.sh <command...>" >&2; exit 2; }

# has_entries <file>: at least one line that is neither empty nor a comment
has_entries() { [ -f "$1" ] && grep -Eq '^[[:space:]]*[^#[:space:]]' "$1"; }

umask 077
dir=$(mktemp -d)
trap 'rm -rf "$dir"' EXIT
if [ -n "${SSH_KNOWN_HOSTS:-}" ]; then
  printf '%s\n' "$SSH_KNOWN_HOSTS" >"$dir/known_hosts"
  echo "with_deploy_key: host keys from the SSH_KNOWN_HOSTS variable" >&2
elif has_entries "$kh_file"; then
  cp "$kh_file" "$dir/known_hosts"
  echo "with_deploy_key: host keys from ${kh_file#"$REPO"/}" >&2
else
  echo "with_deploy_key: no host keys: SSH_KNOWN_HOSTS is empty and ${kh_file#"$REPO"/} has no entry (run infra/scripts/collect_host_keys.sh and commit the file)" >&2
  exit 1
fi
printf '%s\n' "$DEPLOY_SSH_KEY" >"$dir/key"
unset DEPLOY_SSH_KEY
export DEPLOY_SSH_KEY_FILE="$dir/key" DEPLOY_KNOWN_HOSTS="$dir/known_hosts"
"$@"
