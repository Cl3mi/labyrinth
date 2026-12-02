#!/usr/bin/env bash
# with_deploy_key.sh <command...>: runs the command with the environment's deploy
# key and known hosts as files (deploy/scripts/ssh_lib.sh), for the self-hosted
# pipeline jobs:
#   DEPLOY_SSH_KEY   private key (GitHub environment secret)
#   SSH_KNOWN_HOSTS  "<vm name> <key type> <key>" lines (GitHub environment variable)
# Both files are 0600 in a private temporary directory, removed when the command
# ends, also on failure. The key never reaches a command line or the log.
set -euo pipefail

: "${DEPLOY_SSH_KEY:?DEPLOY_SSH_KEY is not set (environment secret)}"
: "${SSH_KNOWN_HOSTS:?SSH_KNOWN_HOSTS is not set (environment variable)}"
[ $# -gt 0 ] || { echo "usage: with_deploy_key.sh <command...>" >&2; exit 2; }

umask 077
dir=$(mktemp -d)
trap 'rm -rf "$dir"' EXIT
printf '%s\n' "$DEPLOY_SSH_KEY" >"$dir/key"
printf '%s\n' "$SSH_KNOWN_HOSTS" >"$dir/known_hosts"
unset DEPLOY_SSH_KEY
export DEPLOY_SSH_KEY_FILE="$dir/key" DEPLOY_KNOWN_HOSTS="$dir/known_hosts"
"$@"
