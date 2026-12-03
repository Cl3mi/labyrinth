#!/usr/bin/env bash
# tests/boot/staging_game.sh: B-04 on a VM booted by `boot_local.sh app-staging
# --memory 1024`. Deploys the staging stacks as the deploy user would (the deploy
# key, from the ops address): deploy/ into ~/labyrinth, the env file of the app and
# db roles with throwaway passwords, the local game image (`docker save | ssh
# docker load`; the public images the VM pulls itself), Postgres, the migration
# job, Traefik + game-1 and node-exporter. The game registers in a fake lobby on
# this machine (reached from the VM through its gateway, 10.1.2.10), never in the
# shared lobby. Then one protocol_smoke game through the forwarded game port.
# Pass: MemAvailable >= 100 MB with everything up after the game, and no OOM kill
# in the kernel log.
# Output: the measurements; the env file is deleted at the end.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
work="$REPO/tests/out/boot/app-staging"
# shellcheck disable=SC1091
source "$work/vm.env"
GAME_IMAGE=${GAME_IMAGE:-labyrinth-server:dev}
RUN_ID=${RUN_ID:-$(date -u +%Y%m%dT%H%M%SZ)}
lobby_port=18081
fails=0

ssh_opts=(-p "$SSH_PORT" -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null -o LogLevel=ERROR
          -o ConnectTimeout=10 -o BatchMode=yes)
as_deploy() { ssh -i "$DEPLOY_KEY" "${ssh_opts[@]}" deploy@127.0.0.1 "$@"; }
as_tester() { ssh -i "$KEY" "${ssh_opts[@]}" "$TEST_USER@127.0.0.1" "$@"; }
secret() { od -An -N16 -tx1 /dev/urandom | tr -d ' \n'; }

docker image inspect "$GAME_IMAGE" >/dev/null 2>&1 \
  || { echo "staging_game: image $GAME_IMAGE missing (tests/check.sh image builds it)" >&2; exit 1; }

lobby_log="$work/fake-lobby.log"
python3 "$REPO/tools/fake-lobby/fake_lobby.py" --host 127.0.0.1 --port "$lobby_port" --ttl 30 >"$lobby_log" 2>&1 &
lobby_pid=$!
envfile="$work/staging.env"
trap 'kill "$lobby_pid" 2>/dev/null || true; rm -f "$envfile"' EXIT

# env file: render_env.py staging app + db, then the local-only changes: the image
# by tag (a loaded image has no registry digest), the fake lobby, Alloy labels
# (agents/compose.yml interpolates them even when Alloy is not started)
# shellcheck source-path=SCRIPTDIR source=../lib/test_envs.sh
source "$REPO/tests/lib/test_envs.sh"
test_envs_dir "$work/envs"
(
  umask 077
  export DEPLOY_ENVS_DIR="$work/envs"
  export DB_APP_PASSWORD DB_OWNER_PASSWORD DB_MONITOR_PASSWORD S3_ACCESS_KEY=unused S3_SECRET_KEY=unused
  DB_APP_PASSWORD=$(secret) DB_OWNER_PASSWORD=$(secret) DB_MONITOR_PASSWORD=$(secret)
  {
    python3 "$REPO/deploy/scripts/render_env.py" staging app --digest "$(docker image inspect -f '{{.Id}}' "$GAME_IMAGE")"
    python3 "$REPO/deploy/scripts/render_env.py" staging db
  } | grep -Ev '^(IMAGE|MANAGEMENT_API_URL|SERVER_PUBLICHOST)=' >"$envfile"
  printf "%s='%s'\n" IMAGE "$GAME_IMAGE" MANAGEMENT_API_URL "http://$HOST_IP:$lobby_port" \
    SERVER_PUBLICHOST 127.0.0.1 ALLOY_ENV staging ALLOY_VM app-staging >>"$envfile"
)

start=$SECONDS
echo "== deploy/ and migrations to ~deploy/labyrinth"
tar -C "$REPO/deploy" --exclude=__pycache__ -cf - . | as_deploy 'mkdir -p labyrinth && tar -xf - -C labyrinth'
tar -C "$REPO/Labyrinth.Server/src/main/resources/db/migration" -cf - . \
  | as_deploy 'mkdir -p labyrinth/db/migrations && tar -xf - -C labyrinth/db/migrations'
as_deploy 'umask 077; cat >labyrinth/.env && cp labyrinth/.env labyrinth/db/.env' <"$envfile"

echo "== game image $GAME_IMAGE (docker save | docker load)"
docker save "$GAME_IMAGE" | as_deploy docker load

compose='docker compose --env-file .env -f app/compose.yml -f db/compose.yml -f db/compose.staging.yml'
echo "== Postgres, migration job, Traefik + game-1, node-exporter"
as_deploy "cd labyrinth && $compose up -d --quiet-pull --wait --wait-timeout 300 postgres \
  && db/migrate.sh staging \
  && $compose up -d --quiet-pull --wait --wait-timeout 300 traefik game-1 \
  && docker compose --env-file .env -f agents/compose.yml up -d --quiet-pull --wait --wait-timeout 120 node-exporter"
echo "stack up after $((SECONDS - start)) s"
as_deploy 'docker ps --format "{{.Names}} {{.Status}}"'

echo "== fake lobby entry"
entry=""
for _ in $(seq 1 30); do
  entry=$(curl -fsS "http://127.0.0.1:$lobby_port/servers" 2>/dev/null \
    | python3 -c 'import json,sys; print(" ".join(s["name"] + "|" + s["status"] for s in json.load(sys.stdin)))' || true)
  [ -n "$entry" ] && break
  sleep 2
done
echo "lobby: $entry"
[ "$entry" = "Team02 Staging #1|LOBBY" ] || { echo "FAIL lobby entry: expected [Team02 Staging #1|LOBBY], actual [$entry]"; fails=$((fails + 1)); }

echo "== protocol_smoke --game through 127.0.0.1:$GAME_FWD_PORT -> VM :$GAME_PORT (source 10.1.2.10)"
if python3 "$REPO/loadtest/smoke/protocol_smoke.py" --url "ws://127.0.0.1:$GAME_FWD_PORT/game" --game \
     --name-prefix "b04-$RUN_ID" --timeout 300; then
  echo "ok   protocol_smoke game"
else
  echo "FAIL protocol_smoke game"; fails=$((fails + 1))
fi
games=$(as_deploy "docker exec labyrinth-postgres psql -X -qtA -U postgres -d labyrinth -c \"SELECT count(*) FROM game WHERE status = 'FINISHED'\"" || echo "?")
echo "finished games in the staging DB: $games"

echo "== memory after the game"
as_tester 'free -m; echo; swapon --show; echo; sudo docker stats --no-stream --format "{{.Name}} {{.MemUsage}}"'
avail=$(as_tester "awk '/MemAvailable/ {print int(\$2 / 1024)}' /proc/meminfo")
total=$(as_tester "awk '/MemTotal/ {print int(\$2 / 1024)}' /proc/meminfo")
oom=$(as_tester "sudo dmesg | grep -Ei 'out of memory|oom-kill|killed process' || true")
echo "MemTotal ${total} MiB, MemAvailable ${avail} MiB"
echo "OOM lines in dmesg: ${oom:-none}"
if [ "$avail" -ge 100 ]; then echo "ok   MemAvailable ${avail} MiB >= 100"; else echo "FAIL MemAvailable: expected >= 100, actual $avail"; fails=$((fails + 1)); fi
if [ -z "$oom" ]; then echo "ok   no OOM kill"; else echo "FAIL OOM kill in dmesg"; fails=$((fails + 1)); fi

[ "$fails" -eq 0 ] || { echo "staging_game: $fails check(s) failed"; exit 1; }
echo "staging_game: B-04 passed"
