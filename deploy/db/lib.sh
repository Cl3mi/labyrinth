# shellcheck shell=bash
# Shared helpers of the DB host scripts (migrate.sh, backup/*.sh). Sourced, not run.
#
# Configuration (environment; the defaults are the DB host's):
#   DB_ENV_FILE    rendered env file of the db role (render_env.py <env> db), default
#                  <this directory>/.env; a key already set in the environment wins
#   DB_CONTAINER   the Postgres container, default labyrinth-postgres
#
# Secrets are read from the environment or that file only, handed to containers
# by variable name (docker -e NAME), never on a command line, never printed.

DB_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
DB_CONTAINER=${DB_CONTAINER:-labyrinth-postgres}
# Pinned like every image (tag + digest). tests/lib/tools.sh pins the same one for
# laptops; tests/backup/test_backup.sh checks that both agree.
AWS_CLI_IMAGE='amazon/aws-cli:2.42.0@sha256:a731f68fd7e3a3d084e5936b8213042fe4efc67d4ee89d6415f04d0e88036948'

# log_tag <tag>: the prefix of every log line.
log_tag() { LOG_TAG=$1; }
log() { printf '%s\n' "${LOG_TAG:-db}: $*"; }
die() {
  printf '%s\n' "${LOG_TAG:-db}: ERROR: $*" >&2
  exit 1
}

# check_env_name <env>: local, staging or prod.
check_env_name() {
  case ${1:-} in
    local|staging|prod) ;;
    *) die "environment: expected local, staging or prod, got '${1:-}'" ;;
  esac
}

# _from_env_file <KEY>: sets KEY from $DB_ENV_FILE (lines KEY='value' as
# render_env.py writes them) unless the environment already has it.
_from_env_file() {
  local key=$1 line file=${DB_ENV_FILE:-$DB_DIR/.env}
  [ -z "${!key:-}" ] && [ -r "$file" ] || return 0
  line=$(grep -m1 "^$key=" "$file") || return 0
  line=${line#*=}
  line=${line#\'}
  printf -v "$key" '%s' "${line%\'}"
}

# load_env <KEY>...: each KEY from the environment or the env file; dies naming
# the first missing key, never a value.
load_env() {
  local key
  for key in "$@"; do
    _from_env_file "$key"
    [ -n "${!key:-}" ] || die "$key is not set (neither in the environment nor in ${DB_ENV_FILE:-$DB_DIR/.env})"
  done
}

# check_backup_env <env>: if the env file names its environment (BACKUP_ENV), it
# must be <env>, so a staging host never writes under prod/ or the other way round.
check_backup_env() {
  _from_env_file BACKUP_ENV
  if [ -n "${BACKUP_ENV:-}" ] && [ "$BACKUP_ENV" != "$1" ]; then
    die "this host belongs to '$BACKUP_ENV', not '$1'"
  fi
}

# owner_exec [-i] <command...>: a Postgres client tool inside the DB container as
# labyrinth_owner over 127.0.0.1 (the only address pg_hba allows the owner from),
# database labyrinth. -i forwards stdin. Needs DB_OWNER_PASSWORD (load_env).
owner_exec() {
  local stdin=()
  if [ "${1:-}" = -i ]; then
    stdin=(-i)
    shift
  fi
  PGPASSWORD=$DB_OWNER_PASSWORD docker exec "${stdin[@]}" -e PGPASSWORD \
    -e PGHOST=127.0.0.1 -e PGPORT=5432 -e PGUSER=labyrinth_owner -e PGDATABASE=labyrinth \
    "$DB_CONTAINER" "$@"
}

# wait_db [seconds]: until the server accepts TCP connections (pg_isready against
# 127.0.0.1, which the entrypoint's temporary init server never listens on).
wait_db() {
  local end=$((SECONDS + ${1:-60}))
  until docker exec "$DB_CONTAINER" pg_isready -q -h 127.0.0.1 -p 5432 -U labyrinth_monitor -d postgres >/dev/null 2>&1; do
    [ "$SECONDS" -lt "$end" ] || die "Postgres in container $DB_CONTAINER not ready within ${1:-60}s"
    sleep 1
  done
}

# s3 <aws args...>: AWS CLI against $S3_ENDPOINT with S3_ACCESS_KEY/S3_SECRET_KEY
# (load_env), native if installed, otherwise the pinned image. stdin and stdout
# are streamed. Retries throttling (the platform answers the first upload into a
# new bucket with 503 SlowDown).
s3() {
  (
    export AWS_ACCESS_KEY_ID=$S3_ACCESS_KEY AWS_SECRET_ACCESS_KEY=$S3_SECRET_KEY
    export AWS_DEFAULT_REGION=${S3_REGION:-us-east-1} AWS_RETRY_MODE=standard AWS_MAX_ATTEMPTS=5
    if type -P aws >/dev/null; then
      exec aws --endpoint-url "$S3_ENDPOINT" "$@"
    fi
    exec docker run --rm -i --network host --user "$(id -u):$(id -g)" \
      --read-only --tmpfs /tmp --cap-drop ALL --security-opt no-new-privileges --memory 256m \
      -e HOME=/tmp -e AWS_ACCESS_KEY_ID -e AWS_SECRET_ACCESS_KEY -e AWS_DEFAULT_REGION \
      -e AWS_RETRY_MODE -e AWS_MAX_ATTEMPTS \
      "$AWS_CLI_IMAGE" --endpoint-url "$S3_ENDPOINT" "$@"
  )
}
