#!/usr/bin/env bash
# Roles and database, run once by the Postgres entrypoint when the data directory
# is empty, as the superuser over the local socket.
#   labyrinth_owner    owns the database and the schema; migration job, backups
#   labyrinth_app      what the game containers use: SELECT, INSERT, UPDATE, DELETE
#                      on the tables (default privileges for everything the owner
#                      creates), no DDL, so a compromised game cannot drop tables
#   labyrinth_monitor  pg_monitor, for the metrics exporter; it can log in only
#                      once DB_MONITOR_PASSWORD is set (otherwise it has none)
# Passwords come from the environment and reach the server through psql's
# \getenv, so they are on no command line and never echoed.
set -euo pipefail
: "${DB_OWNER_PASSWORD:?DB_OWNER_PASSWORD is not set}"
: "${DB_APP_PASSWORD:?DB_APP_PASSWORD is not set}"
export DB_MONITOR_PASSWORD=${DB_MONITOR_PASSWORD:-}

psql -v ON_ERROR_STOP=1 -X -q --username postgres --dbname postgres <<'SQL'
\getenv owner_pw DB_OWNER_PASSWORD
\getenv app_pw DB_APP_PASSWORD
\getenv monitor_pw DB_MONITOR_PASSWORD
SET password_encryption = 'scram-sha-256';
CREATE ROLE labyrinth_owner LOGIN PASSWORD :'owner_pw';
CREATE ROLE labyrinth_app LOGIN PASSWORD :'app_pw';
SELECT :'monitor_pw' <> '' AS has_monitor_pw \gset
\if :has_monitor_pw
CREATE ROLE labyrinth_monitor LOGIN PASSWORD :'monitor_pw';
\else
CREATE ROLE labyrinth_monitor LOGIN;
\endif
GRANT pg_monitor TO labyrinth_monitor;

CREATE DATABASE labyrinth OWNER labyrinth_owner;
REVOKE ALL ON DATABASE labyrinth FROM PUBLIC;
GRANT CONNECT ON DATABASE labyrinth TO labyrinth_app, labyrinth_monitor;
-- the entrypoint's initial password is not needed any more; the superuser is
-- reachable over the local socket only (pg_hba: peer)
ALTER ROLE postgres PASSWORD NULL;

\connect labyrinth
ALTER SCHEMA public OWNER TO labyrinth_owner;
REVOKE ALL ON SCHEMA public FROM PUBLIC;
GRANT USAGE ON SCHEMA public TO labyrinth_app, labyrinth_monitor;
ALTER DEFAULT PRIVILEGES FOR ROLE labyrinth_owner IN SCHEMA public
  GRANT SELECT, INSERT, UPDATE, DELETE ON TABLES TO labyrinth_app;
ALTER DEFAULT PRIVILEGES FOR ROLE labyrinth_owner IN SCHEMA public
  GRANT USAGE, SELECT ON SEQUENCES TO labyrinth_app;
SQL
echo "01-roles.sh: roles labyrinth_owner, labyrinth_app, labyrinth_monitor and database labyrinth created"
