#!/usr/bin/env bash
# prune.sh <env>: the weekly job (labyrinth-prune.timer). Deletes the versions
# (and delete markers) under s3://$S3_BUCKET/<env>/ that are older than
# $PRUNE_DAYS days (default 14, the bucket's lock period), each by its version ID:
# a plain delete would only add a delete marker and keep the data. The newest
# backup version is always kept, so a backup job that stopped working never ends
# with an empty bucket. A version whose lock has not expired yet is refused by S3
# (AccessDenied); that is logged and is not an error. Other errors make the exit
# code 1 after all versions were tried.
#
# Configuration: S3_ENDPOINT, S3_BUCKET as backup.sh; PRUNE_DAYS. Needs
# S3_ACCESS_KEY, S3_SECRET_KEY.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source-path=SCRIPTDIR source=../lib.sh
source "$HERE/../lib.sh"
log_tag prune

[ $# -eq 1 ] || die "usage: prune.sh <local|staging|prod>"
env=$1
check_env_name "$env"
log_tag "prune $env"
check_backup_env "$env"
S3_ENDPOINT=${S3_ENDPOINT:-https://s3.cloud.dibse.at}
S3_BUCKET=${S3_BUCKET:-team02-backups}
PRUNE_DAYS=${PRUNE_DAYS:-14}
[[ $PRUNE_DAYS =~ ^[0-9]+$ ]] || die "PRUNE_DAYS: expected a number of days, got '$PRUNE_DAYS'"
load_env S3_ACCESS_KEY S3_SECRET_KEY

cutoff=$(( $(date +%s) - PRUNE_DAYS * 86400 ))
# one line per version / delete marker: kind, LastModified, key, version ID
# shellcheck disable=SC2016 # backticks are JMESPath literals, not command substitution
listing=$(s3 s3api list-object-versions --bucket "$S3_BUCKET" --prefix "$env/" --output text \
            --query '[Versions[].[`"V"`, LastModified, Key, VersionId], DeleteMarkers[].[`"M"`, LastModified, Key, VersionId]][]' \
            </dev/null) || die "listing s3://$S3_BUCKET/$env/ failed"
# newest backup version: kept whatever its age
newest=$(awk -F'\t' '$1 == "V"' <<<"$listing" | sort -t$'\t' -k2,2 | tail -1 | cut -f4)

deleted=0 refused=0 failed=0 kept=0
while IFS=$'\t' read -r kind modified key version <&3; do
  if [ -z "${version:-}" ] || [ "$version" = None ]; then continue; fi
  if [ "$kind" = V ] && [ "$version" = "$newest" ]; then kept=$((kept + 1)); continue; fi
  [ "$(date -d "$modified" +%s)" -lt "$cutoff" ] || { kept=$((kept + 1)); continue; }
  what="$key version $version ($modified)"
  [ "$kind" = V ] || what="$key delete marker $version ($modified)"
  if out=$(s3 s3api delete-object --bucket "$S3_BUCKET" --key "$key" --version-id "$version" </dev/null 2>&1); then
    log "deleted $what"
    deleted=$((deleted + 1))
  elif grep -q AccessDenied <<<"$out"; then
    log "refused $what: retention not expired yet"
    refused=$((refused + 1))
  else
    log "failed $what: $(tr '\n' ' ' <<<"$out")"
    failed=$((failed + 1))
  fi
done 3<<<"$listing"

log "older than $PRUNE_DAYS days: deleted=$deleted refused=$refused failed=$failed, kept=$kept"
[ "$failed" -eq 0 ]
