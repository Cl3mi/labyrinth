#!/usr/bin/env bash
# restore.sh <env> -: restores a plaintext custom-format dump from stdin into the
# database labyrinth, as labyrinth_owner, in one transaction: on any error nothing
# changes. Existing objects of the dump are dropped first (--clean --if-exists).
# Run on the DB host by tools/restore_from_laptop.sh over SSH
# (`sudo -u deploy .../restore.sh <env> -`): the dump is decrypted on the laptop,
# the age private key never reaches a VM. game_snapshot comes back empty (its
# rows are not in the backups); each game server marks its running games without
# snapshot as aborted at its next start.
# DB_CONTAINER, DB_ENV_FILE: see ../lib.sh. Needs DB_OWNER_PASSWORD.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source-path=SCRIPTDIR source=../lib.sh
source "$HERE/../lib.sh"
log_tag restore

if [ $# -ne 2 ] || [ "$2" != - ]; then
  die "usage: restore.sh <local|staging|prod> -   (the dump on stdin)"
fi
env=$1
check_env_name "$env"
log_tag "restore $env"
check_backup_env "$env"
load_env DB_OWNER_PASSWORD
[ ! -t 0 ] || die "expected the dump on stdin, got a terminal"

start=$SECONDS
owner_exec -i pg_restore --clean --if-exists --single-transaction --no-password -d labyrinth \
  || die "pg_restore failed, the database is unchanged"
log "restored into database labyrinth in $((SECONDS - start)) s"
