#!/usr/bin/env bash
# restore_from_laptop.sh <env> <object|latest> <age-key-file> <ssh-host>
#
# Restores a nightly backup into the database of <env>, run from a team laptop:
#   1. downloads s3://$S3_BUCKET/<env>/<object> (or the newest one for "latest");
#   2. decrypts it HERE with the age private key; the key never leaves the laptop,
#      not even through stdin of a remote command;
#   3. only when decryption succeeded completely (age authenticates the whole
#      file), streams the plaintext dump over SSH into
#      `sudo -u deploy <db dir>/backup/restore.sh <env> -` on <ssh-host>, which
#      restores it in one transaction.
# Check the result afterwards with tools/db_fingerprint.sql on the DB host.
#
#   <object>  a key under <env>/ (e.g. 2026-12-01T0200Z.dump.age) or the full key
#             (<env>/...); "latest" picks the most recently written object
#   S3 access: AWS_ACCESS_KEY_ID / AWS_SECRET_ACCESS_KEY of the project (exported).
#   S3_ENDPOINT    default https://s3.cloud.dibse.at
#   S3_BUCKET      default team02-backups
#   RESTORE_SSH    the ssh command, default ssh (BatchMode, so it never prompts)
#   REMOTE_RESTORE the restore command on the host, default
#                  sudo -u deploy /home/deploy/labyrinth/db/backup/restore.sh
# aws and age come from tests/lib/tools.sh: native if installed, otherwise the
# pinned images, so every laptop runs the same versions.
# The plaintext dump lives in a private temp directory (umask 077) and is removed
# at exit.
# shellcheck source-path=SCRIPTDIR source=../tests/lib/tools.sh
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
source "$HERE/../tests/lib/tools.sh"

die() {
  printf 'restore_from_laptop: ERROR: %s\n' "$*" >&2
  exit 1
}
log() { printf 'restore_from_laptop: %s\n' "$*"; }

[ $# -eq 4 ] || die "usage: restore_from_laptop.sh <local|staging|prod> <object|latest> <age-key-file> <ssh-host>"
env=$1 object=$2 key_file=$3 host=$4
case $env in local|staging|prod) ;; *) die "environment: expected local, staging or prod, got '$env'" ;; esac
[ -r "$key_file" ] || die "age key file $key_file is not readable"
: "${AWS_ACCESS_KEY_ID:?export AWS_ACCESS_KEY_ID (project S3 key)}"
: "${AWS_SECRET_ACCESS_KEY:?export AWS_SECRET_ACCESS_KEY (project S3 key)}"
export AWS_DEFAULT_REGION=${AWS_DEFAULT_REGION:-us-east-1} AWS_RETRY_MODE=standard AWS_MAX_ATTEMPTS=5
S3_ENDPOINT=${S3_ENDPOINT:-https://s3.cloud.dibse.at}
S3_BUCKET=${S3_BUCKET:-team02-backups}
RESTORE_SSH=${RESTORE_SSH:-ssh}
REMOTE_RESTORE=${REMOTE_RESTORE:-sudo -u deploy /home/deploy/labyrinth/db/backup/restore.sh}

umask 077
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
start=$SECONDS

if [ "$object" = latest ]; then
  key=$(aws --endpoint-url "$S3_ENDPOINT" s3api list-objects-v2 --bucket "$S3_BUCKET" --prefix "$env/" \
          --query 'max_by(Contents, &LastModified).Key' --output text </dev/null) \
    || die "listing s3://$S3_BUCKET/$env/ failed"
  if [ -z "$key" ] || [ "$key" = None ]; then die "no backup under s3://$S3_BUCKET/$env/"; fi
else
  key=$object
  [[ $key == "$env/"* ]] || key="$env/$key"
fi

log "downloading s3://$S3_BUCKET/$key"
aws --endpoint-url "$S3_ENDPOINT" s3 cp --only-show-errors "s3://$S3_BUCKET/$key" - </dev/null >"$work/dump.age" \
  || die "download of s3://$S3_BUCKET/$key failed"

log "decrypting locally ($(stat -c %s "$work/dump.age") bytes)"
age -d -i "$key_file" <"$work/dump.age" >"$work/dump" \
  || die "decryption failed (wrong key or damaged object), nothing restored"
rm -f "$work/dump.age"

log "restoring into $env on $host"
"$RESTORE_SSH" -o BatchMode=yes "$host" "$REMOTE_RESTORE $env -" <"$work/dump" \
  || die "restore on $host failed"
log "done in $((SECONDS - start)) s; compare tools/db_fingerprint.sql with the values before"
