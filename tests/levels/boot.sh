#!/usr/bin/env bash
# Level boot (outside the chain; run before every apply): the cloud-init of each
# Stage 2 VM boots locally in QEMU from the Ubuntu 24.04 cloud image
# (tests/boot/boot_local.sh) and is checked over SSH (tests/boot/assert_host.sh).
#   B-01 ops, B-02 app (app-prod), B-03 db (db-prod): assert_host.sh passes
#   B-05 app: infra/scripts/collect_host_keys.sh and team_users.sh against the
#        running VM: host keys collected; a second team user added (login, sudo,
#        same setup as the cloud-init user), removed (login refused), re-added
#        (tests/boot/team_users_local.sh)
#   F-10 db without data volume: Docker and Postgres stay down; the volume
#        hot-plugged afterwards: mounted, Docker started, assert_host.sh passes;
#        and with two disks that hold something (swap signature, random bytes)
#        instead of a volume: nothing formatted, Docker down, disks unchanged
#   B-04 app-staging in 1024 MB: staging stacks + one protocol_smoke game,
#        MemAvailable >= 100 MB, no OOM kill (tests/boot/staging_game.sh)
#   D-03 app-staging: deploy/scripts/deploy.sh twice (two digests, drain rollout)
#        through a local registry and the fake lobby, host_audit.sh after each,
#        its negative controls (extra listener, .env 0644, a stopped game
#        container on another image) and the trap on SIGTERM
#        (tests/boot/deploy_local.sh)
# One VM at a time (laptop memory); each check removes its VM and disks. Every
# check appends its run to cloud-project/stufe2/evidence/<date>_<id>.txt.
# B-04 needs the game image labyrinth-server:dev (tests/check.sh image builds it).

BOOT_DIR="$REPO_ROOT/tests/boot"
BOOT_EVIDENCE_DIR="$REPO_ROOT/cloud-project/stufe2/evidence"

boot_stop_all() {
  local r
  for r in app app-staging db ops; do "$BOOT_DIR/boot_local.sh" --stop "$r" >/dev/null 2>&1 || true; done
}
TEARDOWN+=(boot_stop_all)

# _boot_evidence <id> <title> <criterion> <commands> <function>: runs the function,
# prints its output and appends a run record to the evidence file.
_boot_evidence() {
  local id=$1 title=$2 criterion=$3 commands=$4 fn=$5 rc=0 out began ended file
  file="$BOOT_EVIDENCE_DIR/$(date -u +%F)_$id.txt"
  out=$(mktemp)
  began=$(date -u +%FT%TZ)
  "$fn" >"$out" 2>&1 || rc=$?
  ended=$(date -u +%FT%TZ)
  cat "$out"
  local new=0
  [ -s "$file" ] || new=1
  {
    if [ "$new" = 1 ]; then
      printf '%s: %s\n%s\n\nCriterion and negative control: evidence/INDEX.md, entry %s.\n' \
        "$id" "$title" "$(printf '%*s' $((${#id} + ${#title} + 2)) '' | tr ' ' '=')" "$id"
    fi
    printf '\n%s\n' "------------------------------------------------------------------------"
    printf 'Run %s .. %s (%s, RUN_ID %s)\n' "$began" "$ended" "$id" "$RUN_ID"
    printf 'Command:   %s\n' "$commands"
    printf 'Criterion: %s\n' "$criterion"
    printf 'Git:       %s%s\n' "$(git -C "$REPO_ROOT" rev-parse --short HEAD)" \
      "$([ -z "$(git -C "$REPO_ROOT" status --porcelain -- infra tests/boot tests/levels/boot.sh)" ] || echo ' + uncommitted changes')"
    printf 'VM:        QEMU/KVM (%s), Ubuntu 24.04 cloud image release-20261017, 2 vCPUs, user-mode network\n' "$QEMU_IMAGE"
    printf 'Host:      %s CPUs, %s MiB available at the start\n' "$(nproc)" "$(awk '/MemAvailable/ {print int($2/1024)}' /proc/meminfo)"
    printf '\n'
    sed 's/^/  /' "$out"
    printf '\nResult: %s\n' "$([ "$rc" -eq 0 ] && echo PASS || echo "FAIL (exit $rc)")"
  } >>"$file"
  rm -f "$out"
  return "$rc"
}

# _boot_profile <role>: boot, assert, stop
_boot_profile() {
  local role=$1 rc=0
  "$BOOT_DIR/boot_local.sh" "$role" || rc=$?
  [ "$rc" -ne 0 ] || "$BOOT_DIR/assert_host.sh" "$role" || rc=$?
  "$BOOT_DIR/boot_local.sh" --stop "$role"
  return "$rc"
}

_b01() { _boot_profile ops; }
_b02() { _boot_profile app; }
_b03() { _boot_profile db; }

boot_b01() {
  _boot_evidence B-01 "boot of the ops profile" "assert_host.sh ops passes" \
    "tests/boot/boot_local.sh ops && tests/boot/assert_host.sh ops" _b01
}
boot_b02() {
  _boot_evidence B-02 "boot of the app profile (app-prod)" "assert_host.sh app passes" \
    "tests/boot/boot_local.sh app && tests/boot/assert_host.sh app" _b02
}
boot_b03() {
  _boot_evidence B-03 "boot of the db profile (db-prod)" "assert_host.sh db passes" \
    "tests/boot/boot_local.sh db && tests/boot/assert_host.sh db" _b03
}

_b05() {
  local rc=0
  "$BOOT_DIR/boot_local.sh" app || rc=$?
  [ "$rc" -ne 0 ] || "$BOOT_DIR/team_users_local.sh" app || rc=$?
  "$BOOT_DIR/boot_local.sh" --stop app
  return "$rc"
}
boot_b05() {
  _boot_evidence B-05 "team users and host keys on a running VM (app profile)" \
    "collect_host_keys.sh writes the VM's own host key (a wrong ops fingerprint is refused); team_users.sh adds a second user who then logs in with sudo, set up like the cloud-init user, AllowUsers = team users + deploy; after its key is removed its login fails; negative control: before the sync the new user's login is refused" \
    "tests/boot/boot_local.sh app && tests/boot/team_users_local.sh app" _b05
}

_f10() {
  local rc=0 work="$REPO_ROOT/tests/out/boot/db" fails=0 t
  "$BOOT_DIR/boot_local.sh" db --no-data-disk || { "$BOOT_DIR/boot_local.sh" --stop db; return 1; }
  # shellcheck disable=SC1091
  source "$work/vm.env"
  vm() {
    ssh -i "$KEY" -p "$SSH_PORT" -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null \
      -o LogLevel=ERROR -o ConnectTimeout=10 -o BatchMode=yes "$TEST_USER@127.0.0.1" "$@"
  }
  f10_expect() {
    if [ "$2" = "$3" ]; then echo "ok   $1"; else printf 'FAIL %s: expected [%s], actual [%s]\n' "$1" "$2" "$3"; fails=$((fails + 1)); fi
  }
  echo "== without the data volume (60 s after cloud-init: four retries of team02-data.service)"
  sleep 60
  vm 'lsblk -dno NAME,TYPE,SIZE; systemctl status team02-data --no-pager | sed -n 3,6p; sudo journalctl -u team02-data --no-pager -o cat | grep prepare-data | tail -3' || true
  f10_expect "docker.service" "inactive" "$(vm systemctl is-active docker || true)"
  f10_expect "docker.service condition" "no" "$(vm systemctl show -p ConditionResult --value docker)"
  f10_expect "/srv/data mounted" "no" "$(vm 'mountpoint -q /srv/data && echo yes || echo no')"
  f10_expect "Postgres directory" "absent" "$(vm 'test -e /srv/data/postgres && echo present || echo absent')"
  f10_expect "postgres processes" "0" "$(vm 'pgrep -c postgres || true')"
  f10_expect "docker ps as deploy" "refused" "$(vm 'sudo -u deploy docker ps >/dev/null 2>&1 && echo answered || echo refused')"
  f10_expect "data service retrying" "activating" "$(vm systemctl is-active team02-data || true)"
  echo "== the volume is hot-plugged (as CloudStack attaches it after a replaced VM booted)"
  "$BOOT_DIR/boot_local.sh" --attach-data db
  t=$SECONDS
  until [ "$(vm systemctl is-active docker 2>/dev/null || true)" = active ] || [ $((SECONDS - t)) -gt 120 ]; do sleep 3; done
  f10_expect "docker.service after the volume appeared" "active" "$(vm systemctl is-active docker || true)"
  echo "docker started $((SECONDS - t)) s after the hot-plug"
  vm 'sudo journalctl -u team02-data --no-pager -o cat | grep prepare-data | tail -4' || true
  "$BOOT_DIR/assert_host.sh" db || fails=$((fails + 1))
  "$BOOT_DIR/boot_local.sh" --stop db
  [ "$fails" -eq 0 ] || rc=1
  return "$rc"
}
boot_f10() {
  _boot_evidence F-10 "VM boot without data volume" \
    "without the volume docker.service stays inactive and nothing of Postgres exists or runs; negative control: with the volume (hot-plugged) Docker starts and assert_host.sh db passes" \
    "tests/boot/boot_local.sh db --no-data-disk; checks over SSH; tests/boot/boot_local.sh --attach-data db; tests/boot/assert_host.sh db" _f10
}

# F-10, foreign disks: no data volume, but two disks that hold something: one
# with a swap signature (not ext4) and one with random bytes and no signature.
# Neither may be formatted: Docker stays down and both disks are unchanged.
_f10_foreign() {
  local fx="$REPO_ROOT/tests/out/boot-foreign" fails=0 before after work="$REPO_ROOT/tests/out/boot/db"
  rm -rf "$fx"
  mkdir -p "$fx"
  truncate -s 2G "$fx/signature.img" "$fx/random.img"
  mkswap -q "$fx/signature.img" >/dev/null
  dd if=/dev/urandom of="$fx/random.img" bs=1M count=4 conv=notrunc status=none
  before=$(for f in "$fx"/*.img; do head -c 8M "$f" | sha256sum | cut -c1-16; done | tr '\n' ' ')
  "$BOOT_DIR/boot_local.sh" db --no-data-disk --extra-disk "$fx/signature.img" --extra-disk "$fx/random.img" \
    || { "$BOOT_DIR/boot_local.sh" --stop db; rm -rf "$fx"; return 1; }
  # shellcheck disable=SC1091
  source "$work/vm.env"
  vm() {
    ssh -i "$KEY" -p "$SSH_PORT" -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null \
      -o LogLevel=ERROR -o ConnectTimeout=10 -o BatchMode=yes "$TEST_USER@127.0.0.1" "$@"
  }
  ff_expect() {
    if [ "$2" = "$3" ]; then echo "ok   $1"; else printf 'FAIL %s: expected [%s], actual [%s]\n' "$1" "$2" "$3"; fails=$((fails + 1)); fi
  }
  sleep 45
  vm 'lsblk -dno NAME,TYPE,SIZE; sudo blkid -p /dev/vdb /dev/vdc; sudo journalctl -u team02-data --no-pager -o cat | grep prepare-data | sort | uniq -c | tail -4' || true
  ff_expect "docker.service" "inactive" "$(vm systemctl is-active docker || true)"
  ff_expect "/srv/data mounted" "no" "$(vm 'mountpoint -q /srv/data && echo yes || echo no')"
  ff_expect "refusal of the random disk logged" "yes" \
    "$(vm "sudo journalctl -u team02-data -o cat | grep -q 'is not zero' && echo yes || echo no")"
  ff_expect "mkfs never ran" "0" "$(vm "sudo journalctl -u team02-data -o cat | grep -c 'formatting the blank disk'" || true)"
  "$BOOT_DIR/boot_local.sh" --stop db
  after=$(for f in "$fx"/*.img; do head -c 8M "$f" | sha256sum | cut -c1-16; done | tr '\n' ' ')
  ff_expect "first 8 MiB of both disks unchanged (sha256)" "$before" "$after"
  ff_expect "swap signature still there" "swap" "$(blkid -p -o value -s TYPE "$fx/signature.img" 2>/dev/null || true)"
  rm -rf "$fx"
  [ "$fails" -eq 0 ]
}
boot_f10_foreign() {
  _boot_evidence F-10 "VM boot without data volume" \
    "foreign disks: with a swap-signature disk and a random-bytes disk (no signature) and no data volume, nothing is formatted, Docker stays inactive and both disks are byte-identical afterwards" \
    "tests/boot/boot_local.sh db --no-data-disk --extra-disk signature.img --extra-disk random.img; checks over SSH; sha256 of the first 8 MiB before/after" _f10_foreign
}

_b04() {
  local rc=0
  "$BOOT_DIR/boot_local.sh" app-staging --memory 1024 || rc=$?
  [ "$rc" -ne 0 ] || "$BOOT_DIR/assert_host.sh" app-staging || rc=$?
  [ "$rc" -ne 0 ] || RUN_ID=$RUN_ID "$BOOT_DIR/staging_game.sh" || rc=$?
  "$BOOT_DIR/boot_local.sh" --stop app-staging
  return "$rc"
}
boot_b04() {
  _boot_evidence B-04 "staging profile in a 1 GB VM with a protocol smoke game" \
    "MemAvailable >= 100 MB with the staging stacks up after one protocol_smoke game, no OOM kill in dmesg" \
    "tests/boot/boot_local.sh app-staging --memory 1024 && tests/boot/assert_host.sh app-staging && tests/boot/staging_game.sh" _b04
}

_d03() {
  local rc=0
  "$BOOT_DIR/boot_local.sh" app-staging || rc=$?
  [ "$rc" -ne 0 ] || RUN_ID=$RUN_ID "$BOOT_DIR/deploy_local.sh" || rc=$?
  "$BOOT_DIR/boot_local.sh" --stop app-staging
  return "$rc"
}
boot_d03() {
  _boot_evidence D-03 "deploy by digest with drain rollout and host audit (local VM)" \
    "both deploys pass host_audit.sh (every game container, stopped ones included, on the deployed digest); the audit finds each negative control (extra listener, .env 0644, a stopped game-1 on another image than the deployed one); after SIGTERM no pause file and no rendered file is left" \
    "tests/boot/boot_local.sh app-staging && tests/boot/deploy_local.sh" _d03
}

level_boot() {
  check boot-b01-ops boot_b01
  check boot-b02-app boot_b02
  check boot-b03-db boot_b03
  check boot-b05-team-users boot_b05
  check boot-f10-no-data-disk boot_f10
  check boot-f10-foreign-disks boot_f10_foreign
  check boot-b04-staging-1g boot_b04
  check boot-d03-deploy-staging boot_d03
}
