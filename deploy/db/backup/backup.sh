#!/usr/bin/env bash
# backup.sh <env>: the nightly job (labyrinth-backup.service, 03:00 Europe/Vienna).
#   0. maintenance.sql (data retention cleanup) as labyrinth_owner; logs the number
#      of games it changed, never names;
#   1. pg_dump -Fc of database labyrinth WITHOUT the rows of game_snapshot: they hold
#      player names and reconnect tokens that the bucket's lock would keep
#      undeletable for 14 days, and a snapshot is useless after 120 s anyway (after
#      a restore each server marks its running games without snapshot as aborted).
#      The table itself is in the dump. Aborts on a dump below 1 KiB or one
#      without table game;
#   2. encrypts it with age to the team's public key (age.pub next to this script);
#      the private key is never on a VM;
#   3. uploads it to s3://$S3_BUCKET/<env>/<UTC YYYY-MM-DDTHHMMZ>.dump.age; the
#      bucket's default Object Lock (COMPLIANCE, 14 days) makes every version
#      undeletable, even with our own key;
#   4. checks the stored size;
#   5. writes labyrinth_backup_last_success_timestamp_seconds{env} and
#      labyrinth_backup_size_bytes{env} for node-exporter's textfile collector
#      (atomic rename), which the BackupTooOld alert reads.
# It never deletes anything; prune.sh removes versions whose lock has expired.
#
# Configuration (environment, defaults for the DB host):
#   S3_ENDPOINT   default https://s3.cloud.dibse.at
#   S3_BUCKET     default team02-backups
#   AGE_PUB       default <this directory>/age.pub (a line "# public key: age1...",
#                 as age-keygen writes it, or the bare recipient)
#   TEXTFILE_DIR  default /var/lib/node_exporter/textfile
#   MIN_DUMP_BYTES smallest plausible dump, default 1024 (an empty database's
#                 dump is smaller; a migrated one with no rows is ~10 KiB)
#   DB_CONTAINER, DB_ENV_FILE: see ../lib.sh. Needs DB_OWNER_PASSWORD, S3_ACCESS_KEY,
#   S3_SECRET_KEY (rendered db env file). Needs age (native on the VMs).
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source-path=SCRIPTDIR source=../lib.sh
source "$HERE/../lib.sh"
log_tag backup

[ $# -eq 1 ] || die "usage: backup.sh <local|staging|prod>"
env=$1
check_env_name "$env"
log_tag "backup $env"
check_backup_env "$env"

S3_ENDPOINT=${S3_ENDPOINT:-https://s3.cloud.dibse.at}
S3_BUCKET=${S3_BUCKET:-team02-backups}
AGE_PUB=${AGE_PUB:-$HERE/age.pub}
TEXTFILE_DIR=${TEXTFILE_DIR:-/var/lib/node_exporter/textfile}
MIN_DUMP_BYTES=${MIN_DUMP_BYTES:-1024}
[[ $MIN_DUMP_BYTES =~ ^[0-9]+$ ]] || die "MIN_DUMP_BYTES: expected a number of bytes, got '$MIN_DUMP_BYTES'"

# Everything that can be checked before touching the database.
[ -r "$AGE_PUB" ] || die "age.pub missing ($AGE_PUB): the team's age public key must be committed as deploy/db/backup/age.pub; no backup without encryption"
recipient=$(grep -o -m1 'age1[02-9ac-hj-np-z]\{58\}' "$AGE_PUB" || true)
[ -n "$recipient" ] || die "no age public key (age1...) in $AGE_PUB (age.pub)"
command -v age >/dev/null || die "age is not installed"
if [ ! -d "$TEXTFILE_DIR" ] || [ ! -w "$TEXTFILE_DIR" ]; then
  die "textfile directory $TEXTFILE_DIR is missing or not writable"
fi
load_env DB_OWNER_PASSWORD S3_ACCESS_KEY S3_SECRET_KEY

umask 077
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
start=$SECONDS

# 0. cleanup
report=$(owner_exec -i psql -X -q -v ON_ERROR_STOP=1 <"$HERE/../maintenance.sql") \
  || die "cleanup (maintenance.sql) failed, no backup"
log "$report"

# 1. dump
owner_exec pg_dump -Fc --exclude-table-data=game_snapshot >"$work/dump" || die "pg_dump failed"
dump_bytes=$(stat -c %s "$work/dump")
[ "$dump_bytes" -ge "$MIN_DUMP_BYTES" ] || die "dump is only $dump_bytes bytes (< $MIN_DUMP_BYTES), not uploading"
# the listing first, then grep: `pg_restore -l | grep -q` would let grep quit at
# the first match, pg_restore die of SIGPIPE and, under pipefail, a good dump fail
toc=$(owner_exec -i pg_restore -l <"$work/dump") || die "pg_restore cannot read the dump, not uploading"
grep -q ' TABLE public game ' <<<"$toc" || die "dump has no table game, not uploading"

# 2. encrypt (no plaintext leaves this host)
age -r "$recipient" <"$work/dump" >"$work/dump.age" || die "age encryption failed"
rm -f "$work/dump"
size=$(stat -c %s "$work/dump.age")

# 3. upload
key="$env/$(date -u +%Y-%m-%dT%H%MZ).dump.age"
s3 s3 cp --only-show-errors - "s3://$S3_BUCKET/$key" <"$work/dump.age" || die "upload to s3://$S3_BUCKET/$key failed"

# 4. verify
stored=$(s3 s3api head-object --bucket "$S3_BUCKET" --key "$key" --query ContentLength --output text </dev/null) \
  || die "head-object for s3://$S3_BUCKET/$key failed"
[ "$stored" = "$size" ] || die "s3://$S3_BUCKET/$key has $stored bytes, expected $size"

# 5. metrics (written only after a verified upload)
tmp=$(mktemp "$TEXTFILE_DIR/.labyrinth_backup_$env.XXXXXX")
cat >"$tmp" <<EOF
# HELP labyrinth_backup_last_success_timestamp_seconds Unix time of the last verified backup upload.
# TYPE labyrinth_backup_last_success_timestamp_seconds gauge
labyrinth_backup_last_success_timestamp_seconds{env="$env"} $(date +%s)
# HELP labyrinth_backup_size_bytes Size of the last uploaded encrypted backup.
# TYPE labyrinth_backup_size_bytes gauge
labyrinth_backup_size_bytes{env="$env"} $size
EOF
chmod 0644 "$tmp"
mv -f "$tmp" "$TEXTFILE_DIR/labyrinth_backup_$env.prom"

log "uploaded s3://$S3_BUCKET/$key ($size bytes encrypted, dump $dump_bytes bytes, $((SECONDS - start)) s)"
