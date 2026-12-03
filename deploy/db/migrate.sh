#!/usr/bin/env bash
# migrate.sh <env>: the migration job. Applies the game server's Flyway migrations
# to the database as labyrinth_owner, before the game containers are (re)started;
# the game containers themselves run with Flyway off and cannot change the schema.
#
#   MIGRATIONS_DIR  the server's db/migration directory (deploy.sh copies it to
#                   <this directory>/migrations; in a checkout the repo's own one
#                   is used when that copy is missing)
#   DB_CONTAINER, DB_ENV_FILE: see lib.sh. Needs DB_OWNER_PASSWORD.
#
# Flyway runs in the network namespace of the Postgres container and connects to
# 127.0.0.1, the address pg_hba allows the owner from in every environment. Its
# image has the same major.minor as flyway-core in Labyrinth.Server/pom.xml's
# dependency tree (11.7), so the job and the server read the history table the
# same way. Afterwards labyrinth_app loses its default write access to that
# history table. Exit code != 0 when anything fails.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
# shellcheck source-path=SCRIPTDIR source=lib.sh
source "$HERE/lib.sh"
log_tag migrate

FLYWAY_IMAGE='flyway/flyway:11.7.2-alpine@sha256:a493a5ef0700f6d1ef4f7b83320f79601071b20749c2eca1d73dd2e352948656'

[ $# -eq 1 ] || die "usage: migrate.sh <local|staging|prod>"
env=$1
check_env_name "$env"
load_env DB_OWNER_PASSWORD

dir=${MIGRATIONS_DIR:-$HERE/migrations}
if [ -z "${MIGRATIONS_DIR:-}" ] && [ ! -d "$dir" ]; then
  dir="$HERE/../../Labyrinth.Server/src/main/resources/db/migration"
fi
[ -d "$dir" ] || die "migrations directory $dir not found"
dir=$(cd "$dir" && pwd)
compgen -G "$dir/V*__*.sql" >/dev/null || die "no migrations (V*__*.sql) in $dir"

wait_db 60
log "$env: migrating with $(find "$dir" -name 'V*__*.sql' | wc -l) migration file(s)"
FLYWAY_PASSWORD=$DB_OWNER_PASSWORD docker run --rm --name "$DB_CONTAINER-migrate" \
  --network "container:$DB_CONTAINER" \
  --user 65534:65534 --read-only --tmpfs /tmp --cap-drop ALL --security-opt no-new-privileges \
  --memory 256m -e JAVA_ARGS=-Xmx128m \
  -e FLYWAY_URL=jdbc:postgresql://127.0.0.1:5432/labyrinth -e FLYWAY_USER=labyrinth_owner \
  -e FLYWAY_PASSWORD -e FLYWAY_LOCATIONS=filesystem:/flyway/sql \
  -e FLYWAY_CONNECT_RETRIES=10 -e REDGATE_DISABLE_TELEMETRY=true \
  -v "$dir:/flyway/sql:ro" \
  "$FLYWAY_IMAGE" -skipCheckForUpdate migrate

# Only the owner may write the migration history (the default privileges grant
# DML on every new table, this one included).
owner_exec psql -X -q -v ON_ERROR_STOP=1 -c 'REVOKE ALL ON flyway_schema_history FROM labyrinth_app'
log "$env: done, schema version $(owner_exec psql -X -qtA -c \
  "SELECT version FROM flyway_schema_history WHERE success AND version IS NOT NULL ORDER BY installed_rank DESC LIMIT 1")"
