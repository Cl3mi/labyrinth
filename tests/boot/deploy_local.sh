#!/usr/bin/env bash
# tests/boot/deploy_local.sh: deploy/scripts/deploy.sh and tests/security/host_audit.sh
# against the VM that `boot_local.sh app-staging` booted (the real cloud-init,
# the real deploy user and key, host keys checked), with local stand-ins for what
# the cloud provides:
#   - registry: a throwaway registry on 127.0.0.1:15000 holds the game image,
#     reached from the VM through an SSH reverse forward of the test user (the
#     deploy key cannot forward), so the deploy really pulls by digest;
#   - lobby: the fake lobby on this machine (the VM reaches it as 10.1.2.10);
#   - env values: a copy of deploy/envs with public_ip 127.0.0.1, the fake lobby
#     and the local registry (DEPLOY_ENVS_DIR); secrets are random throwaways.
# Runs:
#   1. deploy.sh staging <digest A> (ends with host_audit.sh app-staging);
#      the fake lobby lists the game; tests/check.sh remote staging against the
#      forwarded game port; the autoscaler timer works with the deployed config;
#   2. rollout.py --dry-run with a connected client: game-1 stays pending; without
#      the client it would be recreated;
#   3. deploy.sh staging <digest B>: game-1 drained and recreated on B, audit passes;
#      then a deploy of a digest the registry does not have: it fails at the pull,
#      .env stays as it was, and the autoscaler restarts a stopped game-1 from it;
#   4. host_audit negative controls: an extra listener, .env 0644, and (D-03) a
#      stopped game container on another image than the deployed one: each found;
#   5. SIGTERM to deploy.sh while the autoscaler is paused: the trap removes the
#      pause file and the local rendered files.
# Never contacts the shared lobby, a registry outside this machine or the cloud.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
vmdir="$REPO/tests/out/boot/app-staging"
# shellcheck disable=SC1091
source "$vmdir/vm.env"
# shellcheck source-path=SCRIPTDIR source=../lib/test_envs.sh
source "$REPO/tests/lib/test_envs.sh"
GAME_IMAGE=${GAME_IMAGE:-labyrinth-server:dev}
RUN_ID=${RUN_ID:-$(date -u +%Y%m%dT%H%M%SZ)}
REG=s2t-registry
REG_PORT=15000
LOBBY_PORT=18081
REGISTRY_IMAGE='registry:2.8.3@sha256:a3d8aaa63ed8681a604f1dea0aa03f100d5895b6a58ace528858a7b332415373'
fails=0

work=$(mktemp -d)
pids=()
cleanup() {
  local p
  for p in "${pids[@]}"; do kill "$p" 2>/dev/null || true; done
  docker rm -f "$REG" >/dev/null 2>&1 || true
  docker image rm "localhost:$REG_PORT/labyrinth-server:a" "localhost:$REG_PORT/labyrinth-server:b" s2t-rollout-b:latest >/dev/null 2>&1 || true
  rm -rf "$work"
}
trap cleanup EXIT
trap 'exit 143' TERM
trap 'exit 130' INT

ok() { echo "ok   $1"; }
bad() { echo "FAIL $1"; fails=$((fails + 1)); }
expect() { if [ "$2" = "$3" ]; then ok "$1"; else bad "$1: expected [$2], actual [$3]"; fi; }
ssh_opts=(-p "$SSH_PORT" -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null -o LogLevel=ERROR
          -o ConnectTimeout=10 -o BatchMode=yes)
as_tester() { ssh -i "$KEY" "${ssh_opts[@]}" "$TEST_USER@127.0.0.1" "$@"; }
as_deploy() { ssh -i "$DEPLOY_KEY" "${ssh_opts[@]}" deploy@127.0.0.1 "$@"; }
secret() { od -An -N16 -tx1 /dev/urandom | tr -d ' \n'; }

docker image inspect "$GAME_IMAGE" >/dev/null 2>&1 \
  || { echo "deploy_local: image $GAME_IMAGE missing (tests/check.sh image builds it)" >&2; exit 1; }

echo "== registry, two digests of the game image (B = A plus a label)"
docker run -d --name "$REG" -p "127.0.0.1:$REG_PORT:5000" "$REGISTRY_IMAGE" >/dev/null
printf 'FROM %s\nLABEL s2t.rollout=b\n' "$GAME_IMAGE" | docker build -q -t s2t-rollout-b:latest - >/dev/null
digest_of() {
  docker tag "$1" "localhost:$REG_PORT/labyrinth-server:$2"
  docker push -q "localhost:$REG_PORT/labyrinth-server:$2" >/dev/null
  docker image inspect -f '{{range .RepoDigests}}{{println .}}{{end}}' "localhost:$REG_PORT/labyrinth-server:$2" \
    | sed -n "s|^localhost:$REG_PORT/labyrinth-server@||p" | head -1
}
for _ in $(seq 1 20); do curl -fs "http://127.0.0.1:$REG_PORT/v2/" >/dev/null && break; sleep 0.5; done
A=$(digest_of "$GAME_IMAGE" a)
B=$(digest_of s2t-rollout-b:latest b)
echo "A=$A"
echo "B=$B"
[ "$A" != "$B" ] || { echo "deploy_local: both digests equal" >&2; exit 1; }

echo "== reverse forward of the registry into the VM (test user), fake lobby"
ssh -i "$KEY" "${ssh_opts[@]}" -N -o ExitOnForwardFailure=yes -R "$REG_PORT:127.0.0.1:$REG_PORT" \
  "$TEST_USER@127.0.0.1" &
pids+=($!)
python3 "$REPO/tools/fake-lobby/fake_lobby.py" --host 127.0.0.1 --port "$LOBBY_PORT" --ttl 30 >"$work/lobby.log" 2>&1 &
pids+=($!)
sleep 2

test_envs_dir "$work/envs" staging.public_ip='"127.0.0.1"' \
  staging.management_api_url="\"http://$HOST_IP:$LOBBY_PORT\"" \
  staging.image_repo="\"localhost:$REG_PORT/labyrinth-server\""
ssh-keyscan -p "$SSH_PORT" -t ed25519 127.0.0.1 2>/dev/null | sed 's/^[^ ]* /app-staging /' >"$work/known_hosts"
export DEPLOY_ENVS_DIR="$work/envs" DEPLOY_SSH_KEY_FILE="$DEPLOY_KEY" DEPLOY_KNOWN_HOSTS="$work/known_hosts"
export DEPLOY_SSH_OPTS="-p $SSH_PORT" DEPLOY_HOST_APP_STAGING=127.0.0.1 AUDIT_TEAM_USERS=tester
# the reverse forward of the test registry listens on the VM's loopback
export HOST_AUDIT_ALLOW_LOOPBACK="127.0.0.1:$REG_PORT [::1]:$REG_PORT"
# throwaway secrets, kept for this VM's life (the database keeps the passwords it
# was initialised with; boot_local.sh removes the file with the VM's directory)
if [ ! -s "$vmdir/deploy-secrets.env" ]; then
  (umask 077; printf "DB_OWNER_PASSWORD=%s\nDB_APP_PASSWORD=%s\nDB_MONITOR_PASSWORD=%s\n" \
    "$(secret)" "$(secret)" "$(secret)" >"$vmdir/deploy-secrets.env")
fi
set -a
# shellcheck disable=SC1091
. "$vmdir/deploy-secrets.env"
set +a
export S3_ACCESS_KEY=unused S3_SECRET_KEY=unused
image_ref() { echo "localhost:$REG_PORT/labyrinth-server@$1"; }

echo "== 1. deploy.sh staging A"
t=$SECONDS
if "$REPO/deploy/scripts/deploy.sh" staging "$A"; then ok "deploy A (incl. host_audit) in $((SECONDS - t)) s"; else bad "deploy A"; fi
expect "pause file after the deploy" absent "$(as_deploy 'test -e /etc/labyrinth/autoscaler.pause && echo present || echo absent')"
entry=""
for _ in $(seq 1 30); do
  entry=$(curl -fsS "http://127.0.0.1:$LOBBY_PORT/servers" 2>/dev/null \
    | python3 -c 'import json,sys; print(" ".join(s["name"] + "|" + s["uri"] for s in json.load(sys.stdin)))' || true)
  [ -n "$entry" ] && break
  sleep 2
done
expect "fake lobby entry" "Team02 Staging #1|ws://127.0.0.1:9182" "$entry"
if REMOTE_GAME_HOST=127.0.0.1 REMOTE_GAME_PORT="$GAME_FWD_PORT" REMOTE_LOBBY_URL="http://127.0.0.1:$LOBBY_PORT/servers" \
   RUN_ID="$RUN_ID-remote" "$REPO/tests/check.sh" remote staging; then ok "tests/check.sh remote staging"; else bad "tests/check.sh remote staging"; fi
expect "autoscaler timer" active "$(as_deploy 'systemctl is-active labyrinth-autoscaler.timer' || true)"
as_tester 'sudo systemctl start labyrinth-autoscaler.service' || true
as_tester 'sudo journalctl -u labyrinth-autoscaler.service -o cat --no-pager | tail -5' || true
expect "autoscaler pass with the deployed config (metrics file)" "labyrinth_instance_running{env=\"staging\",instance=\"1\"} 1" \
  "$(as_deploy 'grep "instance=\"1\"" /var/lib/node_exporter/textfile/autoscaler.prom | grep running' || true)"

# cAdvisor must name the containers on a freshly installed Docker, which keeps its
# images in the containerd store, as on the cloud VMs (12.12.: cAdvisor v0.53 saw
# no container there, so per-container CPU/RAM was missing; laptops upgraded from
# older Docker keep overlay2 and never show it). Staging runs no cAdvisor, so it is
# started here from the agents compose file and removed again before the audit.
expect "Docker image store in the VM (as on the cloud VMs)" io.containerd.snapshotter.v1 \
  "$(as_deploy "docker info -f '{{range .DriverStatus}}{{if eq (index . 0) \"driver-type\"}}{{index . 1}}{{end}}{{end}}'" || true)"
as_deploy 'cd labyrinth && VM_IP=127.0.0.1 ALLOY_ENV=boot ALLOY_VM=boot docker compose -p agents -f agents/compose.yml up -d --quiet-pull --wait --wait-timeout 120 cadvisor' >/dev/null 2>&1 \
  || as_deploy 'docker logs --tail 5 agents-cadvisor-1' 2>&1 || true
# shellcheck disable=SC2016 # the loop runs on the VM
expect "cAdvisor reports game-1 by name" yes "$(as_deploy 'for _ in $(seq 1 30); do curl -s 127.0.0.1:8080/metrics | grep -q "^container_memory_working_set_bytes{.*name=\"app-game-1-1\"" && { echo yes; exit; }; sleep 2; done; echo no' || true)"
as_deploy 'cd labyrinth && VM_IP=127.0.0.1 ALLOY_ENV=boot ALLOY_VM=boot docker compose -p agents -f agents/compose.yml rm -sf cadvisor' >/dev/null 2>&1 || true

echo "== 2. rollout.py --dry-run with a connected client (new image B)"
python3 "$REPO/loadtest/smoke/idle_client.py" --url "ws://127.0.0.1:$GAME_FWD_PORT/game" --seconds 25 \
  --name-prefix "deploylocal-$RUN_ID" >"$work/idle.log" 2>&1 &
idle=$!
sleep 6
dry=$(as_deploy "cd labyrinth && IMAGE='$(image_ref "$B")' COMPOSE_DIR=\$HOME/labyrinth python3 scripts/rollout.py --env-file .env --dry-run" 2>&1 || true)
echo "$dry"
case $dry in *"connections "[1-9]*"nothing eligible yet"*) ok "connected game-1 not picked" ;; *) bad "connected game-1 not picked" ;; esac
wait "$idle" || true
sleep 2
dry=$(as_deploy "cd labyrinth && IMAGE='$(image_ref "$B")' COMPOSE_DIR=\$HOME/labyrinth python3 scripts/rollout.py --env-file .env --dry-run" 2>&1 || true)
echo "$dry"
case $dry in *"would recreate game-1"*) ok "idle game-1 picked" ;; *) bad "idle game-1 picked" ;; esac

echo "== 3. deploy.sh staging B (drain rollout)"
before=$(as_deploy "docker inspect -f '{{.Id}}' app-game-1-1" || true)
if "$REPO/deploy/scripts/deploy.sh" staging "$B" >"$work/deployB.log" 2>&1; then ok "deploy B (incl. host_audit)"; else bad "deploy B"; fi
grep -E 'recreate|rollout|host_audit|FAIL' "$work/deployB.log" || true
after=$(as_deploy "docker inspect -f '{{.Id}} {{.Config.Image}}' app-game-1-1" || true)
expect "game-1 recreated on B" "yes $(image_ref "$B")" "$([ "${after%% *}" != "$before" ] && echo yes || echo no) ${after#* }"

echo "== 3b. deploy with a digest the registry does not have: old .env stays, the autoscaler still scales"
envsum=$(as_deploy 'sha256sum labyrinth/.env' | cut -d' ' -f1)
bogus="sha256:$(printf '%064d' 0)"
if "$REPO/deploy/scripts/deploy.sh" staging "$bogus" >"$work/deployX.log" 2>&1; then
  bad "deploy with an unknown digest failed"
else ok "deploy with an unknown digest failed"; fi
grep -E 'pull failed|ERROR' "$work/deployX.log" | head -3 || true
expect ".env unchanged after the failed pull" "$envsum" "$(as_deploy 'sha256sum labyrinth/.env' | cut -d' ' -f1)"
expect ".env.new removed" absent "$(as_deploy 'test -e labyrinth/.env.new && echo present || echo absent')"
expect "pause file after the failed deploy" absent "$(as_deploy 'test -e /etc/labyrinth/autoscaler.pause && echo present || echo absent')"
as_deploy 'cd labyrinth && docker compose stop game-1 >/dev/null 2>&1'
as_tester 'sudo systemctl start labyrinth-autoscaler.service' || true
expect "autoscaler started game-1 again (old .env, image B)" "running $(image_ref "$B")" \
  "$(as_deploy "docker inspect -f '{{.State.Status}} {{.Config.Image}}' app-game-1-1" || true)"
as_deploy 'cd labyrinth && docker compose up -d --wait --wait-timeout 120 game-1 >/dev/null 2>&1' || true

echo "== 4. host_audit negative controls"
audit() { "$REPO/tests/security/host_audit.sh" app-staging --image "$(image_ref "$B")" >"$work/audit.log" 2>&1; }
if audit; then ok "audit clean before the controls"; else cat "$work/audit.log"; bad "audit clean before the controls"; fi
as_tester "sudo -u deploy setsid python3 -m http.server 9999 --bind 0.0.0.0 >/dev/null 2>&1 < /dev/null &"
sleep 2
if audit; then bad "extra listener 0.0.0.0:9999 not found"; else grep FAIL "$work/audit.log"; ok "extra listener found"; fi
as_tester "sudo pkill -f 'http.server 9999'" || true
as_deploy 'chmod 0644 labyrinth/.env'
if audit; then bad ".env 0644 not found"; else grep FAIL "$work/audit.log"; ok ".env 0644 found"; fi
as_deploy 'chmod 0600 labyrinth/.env'
# D-03: game-1 stopped and left on B while A is the deployed image (a deploy that
# does not recreate stopped containers would leave exactly this)
as_deploy 'cd labyrinth && docker compose stop game-1 >/dev/null 2>&1'
if "$REPO/tests/security/host_audit.sh" app-staging --image "$(image_ref "$A")" >"$work/audit.log" 2>&1; then
  bad "D-03: stopped game-1 on another image not found"
else grep FAIL "$work/audit.log"; ok "D-03: stopped game-1 on another image found"; fi
as_deploy 'cd labyrinth && docker compose start game-1 >/dev/null 2>&1'
if audit; then ok "audit clean after the controls"; else cat "$work/audit.log"; bad "audit clean after the controls"; fi

echo "== 5. SIGTERM during the deploy: pause file and rendered files removed"
mkdir -p "$work/tmp"
TMPDIR="$work/tmp" "$REPO/deploy/scripts/deploy.sh" staging "$A" >"$work/deployC.log" 2>&1 &
dep=$!
for _ in $(seq 1 240); do
  as_deploy 'test -e /etc/labyrinth/autoscaler.pause' 2>/dev/null && break
  sleep 0.5
done
kill -TERM "$dep" 2>/dev/null || true
rc=0
wait "$dep" || rc=$?
tail -3 "$work/deployC.log"
expect "deploy.sh exit after SIGTERM" 143 "$rc"
expect "pause file after the interrupted deploy" absent "$(as_deploy 'test -e /etc/labyrinth/autoscaler.pause && echo present || echo absent')"
expect "local rendered files after the interrupted deploy" "" "$(find "$work/tmp" -mindepth 1 -print -quit)"

[ "$fails" -eq 0 ] || { echo "deploy_local: $fails check(s) failed"; exit 1; }
echo "deploy_local: all checks passed"
