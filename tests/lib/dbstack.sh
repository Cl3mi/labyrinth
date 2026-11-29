#!/usr/bin/env bash
# Throwaway database from the real DB stack for the DB and backup tests:
# deploy/db/compose.yml + compose.staging.yml (+ tests/db/compose.test.yml: data
# in tmpfs), roles from deploy/db/init, migrated by deploy/db/migrate.sh.
#   Compose project s2t-<p>, container s2t-<p>-pg, network s2t-<p>-net.
# Exports DB_CONTAINER, DB_OWNER_PASSWORD, DB_APP_PASSWORD, DB_MONITOR_PASSWORD
# (random per run) for
# the deploy/db scripts. Never prints a password.
# shellcheck source-path=SCRIPTDIR

DBS_REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"

dbs_compose() {
  local p=$1
  shift
  DBS_NETWORK="s2t-$p-net" DB_CONTAINER="s2t-$p-pg" \
    docker compose -p "s2t-$p" \
      -f "$DBS_REPO_ROOT/deploy/db/compose.yml" -f "$DBS_REPO_ROOT/deploy/db/compose.staging.yml" \
      -f "$DBS_REPO_ROOT/tests/db/compose.test.yml" "$@"
}

_dbs_secret() { od -An -N16 -tx1 /dev/urandom | tr -d ' \n'; }

# dbs_up <p>: fresh Postgres, healthy, not migrated.
dbs_up() {
  local p=$1
  dbs_down "$p"
  export DB_CONTAINER="s2t-$p-pg"
  DB_OWNER_PASSWORD=$(_dbs_secret)
  DB_APP_PASSWORD=$(_dbs_secret)
  DB_MONITOR_PASSWORD=$(_dbs_secret)
  export DB_OWNER_PASSWORD DB_APP_PASSWORD DB_MONITOR_PASSWORD
  dbs_compose "$p" up -d --quiet-pull --wait --wait-timeout 60 postgres
}

# dbs_migrate <p>: the migration job, as the pipeline runs it.
dbs_migrate() {
  "$DBS_REPO_ROOT/deploy/db/migrate.sh" local
}

# By project name only (no files), so it also works when the passwords that the
# files interpolate are not set.
dbs_down() {
  (cd / && docker compose -p "s2t-$1" down -v --remove-orphans) >/dev/null 2>&1 || true
}

# psql_as <role> [psql args...]: psql in the DB container over 127.0.0.1 as one of
# the labyrinth roles (password by environment), SQL on stdin. -qtAX, stops at
# the first error, verbose errors (SQLSTATE).
psql_as() {
  local role=$1 pw
  shift
  case $role in
    labyrinth_owner) pw=$DB_OWNER_PASSWORD ;;
    labyrinth_app) pw=$DB_APP_PASSWORD ;;
    *) echo "psql_as: unknown role $role" >&2; return 2 ;;
  esac
  PGPASSWORD=$pw docker exec -i -e PGPASSWORD "$DB_CONTAINER" \
    psql -qtAX -v ON_ERROR_STOP=1 -v VERBOSITY=verbose -h 127.0.0.1 -U "$role" -d labyrinth "$@"
}

# fingerprint: tools/db_fingerprint.sql as the owner, one "table|count|md5" line
# per table.
fingerprint() {
  psql_as labyrinth_owner <"$DBS_REPO_ROOT/tools/db_fingerprint.sql"
}
