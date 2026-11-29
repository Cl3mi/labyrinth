#!/usr/bin/env bash
# set_monitor_password.sh <env>: sets the password of labyrinth_monitor (the role
# postgres-exporter logs in with) to DB_MONITOR_PASSWORD. Runs on every deploy,
# after migrate.sh: init/01-roles.sh only runs when the data directory is empty,
# so this is what sets the password on an existing database and what applies a
# rotated one. Idempotent.
#
# Runs as the superuser over the container's local socket (peer authentication,
# the only way the superuser can log in): changing another role's password needs
# CREATEROLE, which labyrinth_owner deliberately does not have. The password
# reaches psql by environment (\getenv), never on a command line; if the ALTER
# failed, Postgres would log the failing statement with the password in it
# (and Alloy would ship that line), so this session logs no failing statements.
#   DB_CONTAINER, DB_ENV_FILE: see lib.sh. Needs DB_MONITOR_PASSWORD.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source-path=SCRIPTDIR source=lib.sh
source "$HERE/lib.sh"
log_tag monitor-password

[ $# -eq 1 ] || die "usage: set_monitor_password.sh <local|staging|prod>"
check_env_name "$1"
load_env DB_MONITOR_PASSWORD
wait_db 60

DB_MONITOR_PASSWORD=$DB_MONITOR_PASSWORD docker exec -i -e DB_MONITOR_PASSWORD "$DB_CONTAINER" \
  psql -X -q -v ON_ERROR_STOP=1 -U postgres -d postgres <<'SQL'
\getenv monitor_pw DB_MONITOR_PASSWORD
SET log_min_error_statement = panic;
SET password_encryption = 'scram-sha-256';
ALTER ROLE labyrinth_monitor LOGIN PASSWORD :'monitor_pw';
SQL
log "$1: labyrinth_monitor password set"
