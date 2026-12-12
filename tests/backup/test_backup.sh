#!/usr/bin/env bash
# test_backup.sh: nightly backup, restore from a laptop and Object Lock, against a
# fresh, migrated DB stack (s2t-dbb-*) and a local RustFS (s2t-dbb-s3 on
# 127.0.0.1:$S3_PORT) whose bucket team02-backups has Object Lock with default
# retention COMPLIANCE 14 d, like the real one. A throwaway age key pair is made
# for the run; nothing contacts the real S3 endpoint.
#   R-02 (local): rows -> backup.sh -> fingerprint -> drop table ->
#        restore_from_laptop.sh (ssh replaced by a local pipe) -> fingerprint equal;
#        a corrupted object: age refuses, restore never invoked, DB unchanged;
#        an empty DB: backup.sh exits != 0, metric file unchanged, no upload;
#        a dump below MIN_DUMP_BYTES (threshold raised): same;
#        backup.sh without age.pub: clear error, no upload.
#   R-08: the dump has the game_snapshot table but not its rows (negative control:
#        a dump without the exclude has them); after the restore 0 snapshots, and
#        the game image started with the running game's instance ID marks it
#        ABORTED.
#   S-18: delete by version ID and with --bypass-governance-retention ->
#        AccessDenied; a plain delete only adds a delete marker; prune.sh logs the
#        refusals and exits 0. Negative control: in a GOVERNANCE bucket the
#        bypass delete succeeds. prune.sh deletes old versions where no lock holds
#        (newest kept).
#   No DB password, S3 secret or age private key in any output or container log.
# Never prints snapshot contents. Containers are removed on exit (KEEP_ON_FAIL=1
# keeps the DB of a failed run for tests/debug/collect.sh).
# shellcheck source-path=SCRIPTDIR source=../lib/common.sh source=../lib/tools.sh source=../lib/container.sh source=../lib/db_assert.sh source=../lib/dbstack.sh
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
source "$HERE/../lib/common.sh"
source "$HERE/../lib/tools.sh"
source "$HERE/../lib/container.sh"
source "$HERE/../lib/db_assert.sh"
source "$HERE/../lib/dbstack.sh"

RUSTFS_IMAGE='rustfs/rustfs:1.0.7@sha256:69bd3c4d8d79b74723bfd68c9fbd9085155d4d4b44a5a136d87502f3075cc68c'
P=dbb
S3_PORT=${BACKUP_S3_PORT:-19900}
# shellcheck disable=SC2034 # read by ct_game_run and ct_smoke (container.sh)
GAME_PORT=${BACKUP_GAME_PORT:-19183}
BUCKET=team02-backups
GOV_BUCKET=s2t-governance
PLAIN_BUCKET=s2t-unlocked
R08_INSTANCE=local-r08
BACKUP_SH="$REPO_ROOT/deploy/db/backup/backup.sh"
PRUNE_SH="$REPO_ROOT/deploy/db/backup/prune.sh"
LAPTOP_SH="$REPO_ROOT/tools/restore_from_laptop.sh"
export DB_ASSERT_PG="s2t-$P-pg" DB_ASSERT_USER=postgres

umask 077
TMP=$(mktemp -d)
LOG="$TMP/output.log"

cleanup() {
  local rc=$?
  docker rm -f "s2t-$P-game" "s2t-$P-lobby" "s2t-$P-s3" >/dev/null 2>&1 || true
  if [ "$rc" -eq 0 ] || [ "${KEEP_ON_FAIL:-0}" != 1 ]; then dbs_down "$P"; fi
  rm -rf "$TMP"
  exit "$rc"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

# All output of this script and the scripts it runs also goes to $LOG for the
# final secret scan.
exec > >(tee -a "$LOG") 2>&1

# The deploy scripts find age and aws as on a host without a native install.
export TOOLS_REPO_ROOT AGE_IMAGE AWS_CLI_IMAGE
export -f age age-keygen aws _age_image

_secret() { od -An -N16 -tx1 /dev/urandom | tr -d ' \n'; }

S3_ACCESS_KEY="s2t$(_secret | cut -c1-12)"
S3_SECRET_KEY=$(_secret)
export S3_ACCESS_KEY S3_SECRET_KEY S3_ENDPOINT="http://127.0.0.1:$S3_PORT"
# the laptop side uses the standard AWS variables
export AWS_ACCESS_KEY_ID=$S3_ACCESS_KEY AWS_SECRET_ACCESS_KEY=$S3_SECRET_KEY AWS_DEFAULT_REGION=us-east-1
export AGE_PUB="$TMP/age.pub" TEXTFILE_DIR="$TMP/textfile"
mkdir -p "$TEXTFILE_DIR"
METRIC="$TEXTFILE_DIR/labyrinth_backup_local.prom"

s3api() { aws --endpoint-url "$S3_ENDPOINT" s3api "$@" </dev/null; }
versions_of() { s3api list-object-versions --bucket "$1" --prefix "$2" --query 'Versions[].VersionId' --output text; }

rustfs_up() {
  docker rm -f "s2t-$P-s3" >/dev/null 2>&1 || true
  RUSTFS_ACCESS_KEY=$S3_ACCESS_KEY RUSTFS_SECRET_KEY=$S3_SECRET_KEY \
    docker run -d --name "s2t-$P-s3" -p "127.0.0.1:$S3_PORT:9000" \
      --read-only --cap-drop ALL --security-opt no-new-privileges --memory 256m \
      --tmpfs /data:uid=10001,gid=10001 --tmpfs /logs:uid=10001,gid=10001 --tmpfs /tmp \
      -e RUSTFS_ACCESS_KEY -e RUSTFS_SECRET_KEY "$RUSTFS_IMAGE" >/dev/null
  local i
  for i in $(seq 1 60); do
    s3api list-buckets >/dev/null 2>&1 && return 0
    [ "$i" -lt 60 ] && sleep 0.5
  done
  echo "expected RustFS ready within 30 s, it is not" >&2
  return 1
}

# make_bucket <name> COMPLIANCE|GOVERNANCE|none
make_bucket() {
  if [ "$2" = none ]; then
    s3api create-bucket --bucket "$1" >/dev/null
    s3api put-bucket-versioning --bucket "$1" --versioning-configuration Status=Enabled
  else
    s3api create-bucket --bucket "$1" --object-lock-enabled-for-bucket >/dev/null
    s3api put-object-lock-configuration --bucket "$1" --object-lock-configuration \
      "{\"ObjectLockEnabled\":\"Enabled\",\"Rule\":{\"DefaultRetention\":{\"Mode\":\"$2\",\"Days\":14}}}"
  fi
}

seed() {
  psql_as labyrinth_owner -v iid="$R08_INSTANCE" <<'SQL'
INSERT INTO game (id, instance_id, server_name, status, started_at, ended_at, board_width,
                  board_height, treasure_card_count, bonus_count, turn_time_s, game_duration_s,
                  player_count)
SELECT md5('r02-' || n)::uuid, 'local-1', 'Team02 Local #1', 'FINISHED',
       now() - (n || ' hours')::interval - interval '20 minutes', now() - (n || ' hours')::interval,
       7, 7, 24, n, 60, 1800, 3
FROM generate_series(1, 3) AS n;
INSERT INTO player_result (game_id, player_id, is_bot, placement, score, treasures_collected,
                           steps_taken, tiles_pushed, achievements, ended_game)
SELECT md5('r02-' || n)::uuid, md5('r02-' || n || '-' || p)::uuid, p = 3, p, 30 - p, 6 - p, 40 + p,
       9, CASE WHEN p = 1 THEN 'FIRST_TREASURE,WINNER' ELSE '' END, p = 1
FROM generate_series(1, 3) AS n, generate_series(1, 3) AS p;
-- the running game of R-08, with a fresh snapshot
INSERT INTO game (id, instance_id, server_name, status, started_at, board_width, board_height,
                  treasure_card_count, bonus_count, turn_time_s, game_duration_s, player_count)
VALUES (md5('r08-running')::uuid, :'iid', 'Team02 Local #r08', 'IN_GAME', now() - interval '5 minutes',
        7, 7, 24, 0, 60, 1800, 2);
INSERT INTO game_snapshot (game_id, version, updated_at, state)
VALUES (md5('r08-running')::uuid, 12, now(), '{"players":["placeholder"]}');
SQL
}

R08_GAME=$(python3 -c 'import hashlib,uuid; print(uuid.UUID(hashlib.md5(b"r08-running").hexdigest()))')

echo "== pins"
expect_eq "AWS CLI image in deploy/db/lib.sh (vs tests/lib/tools.sh)" "$AWS_CLI_IMAGE" \
  "$(sed -n "s/^AWS_CLI_IMAGE='\(.*\)'$/\1/p" "$REPO_ROOT/deploy/db/lib.sh")"

echo "== S3 (RustFS), buckets, age key pair"
rustfs_up
make_bucket "$BUCKET" COMPLIANCE
make_bucket "$GOV_BUCKET" GOVERNANCE
make_bucket "$PLAIN_BUCKET" none
s3api get-object-lock-configuration --bucket "$BUCKET"
age-keygen >"$TMP/backup.key" 2>/dev/null
# the committed form of the public key: one comment line
printf '# public key: %s\n' "$(age-keygen -y <"$TMP/backup.key")" >"$AGE_PUB"

echo "== DB stack up, migration job, seed"
dbs_up "$P"
dbs_migrate
seed

echo "== backup.sh without age.pub: refused"
rc=0
AGE_PUB="$TMP/missing.pub" "$BACKUP_SH" local >"$TMP/nopub.out" 2>&1 || rc=$?
cat "$TMP/nopub.out"
[ "$rc" -ne 0 ] || { echo "expected backup.sh without age.pub to fail, it exited 0" >&2; exit 1; }
grep -q 'age.pub' "$TMP/nopub.out" || { echo "expected an error naming age.pub, got: $(cat "$TMP/nopub.out")" >&2; exit 1; }
expect_eq "objects after the refused backup" "None" \
  "$(s3api list-objects-v2 --bucket "$BUCKET" --query 'Contents[].Key' --output text)"

echo "== backup.sh local"
"$BACKUP_SH" local | tee "$TMP/backup.out"
KEY=$(sed -n 's#.*uploaded s3://'"$BUCKET"'/\([^ ]*\) .*#\1#p' "$TMP/backup.out")
[[ $KEY =~ ^local/[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{4}Z\.dump\.age$ ]] \
  || { echo "expected object key local/YYYY-MM-DDTHHMMZ.dump.age, actual [$KEY]" >&2; exit 1; }
SIZE=$(s3api head-object --bucket "$BUCKET" --key "$KEY" --query ContentLength --output text)
cat "$METRIC"
expect_eq "size metric" "labyrinth_backup_size_bytes{env=\"local\"} $SIZE" "$(grep '^labyrinth_backup_size_bytes' "$METRIC")"
ts=$(sed -n 's/^labyrinth_backup_last_success_timestamp_seconds{env="local"} \([0-9]*\)$/\1/p' "$METRIC")
if [ -z "$ts" ] || [ $(( $(date +%s) - ts )) -ge 300 ]; then
  echo "expected a last-success timestamp within the last 5 min, actual [$ts]" >&2
  exit 1
fi
expect_eq "object retention mode" COMPLIANCE \
  "$(s3api get-object-retention --bucket "$BUCKET" --key "$KEY" --query Retention.Mode --output text)"
expect_eq "files in the textfile dir" labyrinth_backup_local.prom "$(cd "$TEXTFILE_DIR" && find . -mindepth 1 -printf '%P\n')"

echo "== dump size guard: a dump below MIN_DUMP_BYTES is not uploaded"
sum_before=$(sha256sum "$METRIC")
versions_before=$(s3api list-object-versions --bucket "$BUCKET" --query 'length(Versions)' --output text)
rc=0
MIN_DUMP_BYTES=1000000000 "$BACKUP_SH" local >"$TMP/guard.out" 2>&1 || rc=$?
cat "$TMP/guard.out"
[ "$rc" -ne 0 ] || { echo "expected backup.sh to fail below MIN_DUMP_BYTES, it exited 0" >&2; exit 1; }
grep -q 'dump is only [0-9]* bytes' "$TMP/guard.out" \
  || { echo "expected the size guard's message, got: $(cat "$TMP/guard.out")" >&2; exit 1; }
expect_eq "metric file after the size guard" "$sum_before" "$(sha256sum "$METRIC")"
expect_eq "object versions after the size guard" "$versions_before" \
  "$(s3api list-object-versions --bucket "$BUCKET" --query 'length(Versions)' --output text)"
echo "size guard: exit $rc, metric unchanged, nothing uploaded"

echo "== fingerprint before"
fingerprint | tee "$TMP/fp-before"
FP_BEFORE=$(grep -E '^(game|player_result)\|' "$TMP/fp-before")
expect_eq "game_snapshot rows before" "game_snapshot|1|" "$(grep '^game_snapshot|' "$TMP/fp-before")"

echo "== R-08: dump scope"
aws --endpoint-url "$S3_ENDPOINT" s3 cp "s3://$BUCKET/$KEY" - </dev/null >"$TMP/obj.age"
age -d -i "$TMP/backup.key" <"$TMP/obj.age" >"$TMP/plain.dump"
docker exec -i "$DB_CONTAINER" pg_restore -l <"$TMP/plain.dump" | grep -E ' (TABLE|TABLE DATA) public ' | tee "$TMP/toc"
grep -q ' TABLE public game_snapshot ' "$TMP/toc" \
  || { echo "expected 'TABLE public game_snapshot' in the dump, it is missing" >&2; exit 1; }
expect_eq "TABLE DATA entries for game_snapshot in the dump" 0 "$(grep -c ' TABLE DATA public game_snapshot ' "$TMP/toc" || true)"
expect_eq "TABLE DATA entries for game and player_result" 2 "$(grep -cE ' TABLE DATA public (game|player_result) ' "$TMP/toc" || true)"
rm -f "$TMP/plain.dump"
echo "-- negative control: dump without --exclude-table-data"
neg=$(PGPASSWORD=$DB_OWNER_PASSWORD docker exec -e PGPASSWORD "$DB_CONTAINER" \
        pg_dump -Fc -h 127.0.0.1 -U labyrinth_owner -d labyrinth \
      | docker exec -i "$DB_CONTAINER" pg_restore -l | grep -c ' TABLE DATA public game_snapshot ' || true)
expect_eq "TABLE DATA entries for game_snapshot without the exclude" 1 "$neg"
echo "negative control detected: the unfiltered dump has the snapshot rows"

echo "== drop table player_result, restore from the laptop"
psql_as labyrinth_owner <<<"DROP TABLE player_result;"
export PIPE_SSH_CALLS="$TMP/ssh-calls"
RESTORE_SSH="$HERE/pipe_ssh.sh" REMOTE_RESTORE="$REPO_ROOT/deploy/db/backup/restore.sh" \
  "$LAPTOP_SH" local latest "$TMP/backup.key" db-host.invalid
expect_eq "ssh calls" "db-host.invalid" "$(cat "$PIPE_SSH_CALLS")"
fingerprint | tee "$TMP/fp-after"
expect_eq "fingerprints of game and player_result after the restore" "$FP_BEFORE" \
  "$(grep -E '^(game|player_result)\|' "$TMP/fp-after")"
expect_eq "game_snapshot rows after the restore" "game_snapshot|0|" "$(grep '^game_snapshot|' "$TMP/fp-after")"

echo "== R-08: server start with the running game's instance ID"
ct_lobby_up "$P"
GAME_INSTANCE_ID=$R08_INSTANCE PG_USER=labyrinth_app CT_PG_PASSWORD=$DB_APP_PASSWORD SPRING_FLYWAY_ENABLED=false \
  ct_game_run "$P"
expect_eq "health of s2t-$P-game" healthy "$(ct_wait_healthy "s2t-$P-game" 120)"
docker logs "s2t-$P-game" 2>&1 | grep -E "Marking orphaned game|Snapshot of game|Could not" | tee "$TMP/r08.log" || true
grep -q "Marking orphaned game $R08_GAME as aborted" "$TMP/r08.log" \
  || { echo "expected the server to log 'Marking orphaned game $R08_GAME as aborted', it did not" >&2; exit 1; }
db_expect "status of the restored running game" "ABORTED snapshots=0" \
  "SELECT status || ' snapshots=' || (SELECT count(*) FROM game_snapshot) FROM game WHERE id = :'gid';" -v gid="$R08_GAME"
echo "restored running game $R08_GAME: $(db_query "SELECT status FROM game WHERE id = :'gid';" -v gid="$R08_GAME"), snapshots 0"
docker rm -f "s2t-$P-game" "s2t-$P-lobby" >/dev/null

echo "== corrupted object: age refuses, restore not invoked"
python3 - "$TMP/obj.age" "$TMP/corrupt.age" <<'PY'
import sys
data = bytearray(open(sys.argv[1], "rb").read())
data[len(data) // 2] ^= 0x01
open(sys.argv[2], "wb").write(data)
PY
CORRUPT_KEY="local/corrupt-$RUN_ID.dump.age"
aws --endpoint-url "$S3_ENDPOINT" s3 cp - "s3://$BUCKET/$CORRUPT_KEY" <"$TMP/corrupt.age" >/dev/null
fingerprint >"$TMP/fp-pre-corrupt"
rm -f "$PIPE_SSH_CALLS"
rc=0
RESTORE_SSH="$HERE/pipe_ssh.sh" REMOTE_RESTORE="$REPO_ROOT/deploy/db/backup/restore.sh" \
  "$LAPTOP_SH" local "$CORRUPT_KEY" "$TMP/backup.key" db-host.invalid || rc=$?
[ "$rc" -ne 0 ] || { echo "expected restore_from_laptop.sh to fail on a corrupted object, it exited 0" >&2; exit 1; }
[ ! -e "$PIPE_SSH_CALLS" ] || { echo "expected no ssh call after a failed decryption, got: $(cat "$PIPE_SSH_CALLS")" >&2; exit 1; }
expect_eq "fingerprint after the refused restore" "$(cat "$TMP/fp-pre-corrupt")" "$(fingerprint)"
echo "corrupted object refused (exit $rc), restore not invoked, DB unchanged"

echo "== S-18: Object Lock"
VID=$(versions_of "$BUCKET" "$KEY")
echo "version $VID of $KEY"
for bypass in "" --bypass-governance-retention; do
  rc=0
  out=$(s3api delete-object --bucket "$BUCKET" --key "$KEY" --version-id "$VID" ${bypass:+"$bypass"} 2>&1) || rc=$?
  echo "delete --version-id ${bypass:-(no bypass)}: exit $rc: $(tr -s '\n' ' ' <<<"$out")"
  if [ "$rc" -eq 0 ] || ! grep -q AccessDenied <<<"$out"; then
    echo "expected AccessDenied for delete by version ID ${bypass}, actual exit $rc: $out" >&2
    exit 1
  fi
done
expect_eq "plain delete creates a delete marker" True \
  "$(s3api delete-object --bucket "$BUCKET" --key "$KEY" --query DeleteMarker --output text)"
expect_eq "versions of $KEY after the deletes" "$VID" "$(versions_of "$BUCKET" "$KEY")"
echo "-- negative control: GOVERNANCE bucket"
GVID=$(aws --endpoint-url "$S3_ENDPOINT" s3api put-object --bucket "$GOV_BUCKET" --key local/x.dump.age \
         --body "$REPO_ROOT/tools/db_fingerprint.sql" --query VersionId --output text </dev/null)
rc=0
s3api delete-object --bucket "$GOV_BUCKET" --key local/x.dump.age --version-id "$GVID" >/dev/null 2>&1 || rc=$?
[ "$rc" -ne 0 ] || { echo "expected GOVERNANCE delete without bypass to be refused" >&2; exit 1; }
s3api delete-object --bucket "$GOV_BUCKET" --key local/x.dump.age --version-id "$GVID" --bypass-governance-retention
expect_eq "versions left in the GOVERNANCE bucket after the bypass delete" "None" "$(versions_of "$GOV_BUCKET" local/)"
echo "negative control detected: GOVERNANCE lets the bypass delete through"

echo "== prune.sh"
before=$(versions_of "$BUCKET" local/ | wc -w)
"$PRUNE_SH" local | tee "$TMP/prune14.out"
expect_eq "versions after prune.sh (14 days)" "$before" "$(versions_of "$BUCKET" local/ | wc -w)"
PRUNE_DAYS=0 "$PRUNE_SH" local | tee "$TMP/prune0.out"
expect_eq "versions after prune.sh with 0 days (locked)" "$before" "$(versions_of "$BUCKET" local/ | wc -w)"
expect_eq "refusals logged by prune.sh" "$((before - 1))" "$(grep -c ': refused .*retention not expired' "$TMP/prune0.out" || true)"
for i in 1 2 3; do
  aws --endpoint-url "$S3_ENDPOINT" s3 cp - "s3://$PLAIN_BUCKET/local/old.dump.age" <<<"v$i" >/dev/null
done
sleep 1 # prune.sh compares whole seconds: a version from this second is not older than 0 days
S3_BUCKET=$PLAIN_BUCKET PRUNE_DAYS=0 "$PRUNE_SH" local | tee "$TMP/prune-plain.out"
expect_eq "versions left in the unlocked bucket (newest kept)" 1 "$(versions_of "$PLAIN_BUCKET" local/ | wc -w)"

echo "== empty DB: backup refused, metric unchanged, nothing uploaded"
sum_before=$(sha256sum "$METRIC")
objects_before=$(s3api list-object-versions --bucket "$BUCKET" --query 'length(Versions)' --output text)
psql_as labyrinth_owner <<<"DROP TABLE game_snapshot, player_result, game, flyway_schema_history;"
rc=0
"$BACKUP_SH" local >"$TMP/empty.out" 2>&1 || rc=$?
cat "$TMP/empty.out"
[ "$rc" -ne 0 ] || { echo "expected backup.sh on an empty DB to fail, it exited 0" >&2; exit 1; }
expect_eq "metric file after the failed backup" "$sum_before" "$(sha256sum "$METRIC")"
expect_eq "object versions after the failed backup" "$objects_before" \
  "$(s3api list-object-versions --bucket "$BUCKET" --query 'length(Versions)' --output text)"

echo "== no secret in any output or container log"
docker logs "$DB_CONTAINER" >"$TMP/pg.log" 2>&1
docker logs "s2t-$P-s3" >"$TMP/s3.log" 2>&1
hits=$(cat "$LOG" "$TMP/pg.log" "$TMP/s3.log" "$TMP/r08.log" "$METRIC" \
         | grep -cF -e "$DB_OWNER_PASSWORD" -e "$DB_APP_PASSWORD" -e "$S3_SECRET_KEY" -e "AGE-SECRET-KEY" || true)
expect_eq "lines with a DB password, the S3 secret or an age private key" 0 "$hits"
echo "PASS test_backup"
