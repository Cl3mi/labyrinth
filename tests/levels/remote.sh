#!/usr/bin/env bash
# Level remote <env> [--public] (outside the chain): checks a deployed environment
# (staging or prod). The pipeline's verify jobs run it on the runner on ops, which
# reaches the app VM's internal address; --public runs it against the public
# address from a laptop on the VPN.
#   remote-probe   WebSocket handshake on game-1 through Traefik answers 101
#   remote-smoke   protocol_smoke.py lobby scenario on game-1
#   remote-game    staging only: protocol_smoke.py --game to GAME_OVER (never on
#                  prod, where real players may be waiting in a lobby)
#   remote-lobby   the lobby lists "<name prefix> #1" with ws://<public ip>:<port 1>
# Values from deploy/envs/<env>.json (DEPLOY_ENVS_DIR replaces the directory).
# Overrides for local tests: REMOTE_GAME_HOST, REMOTE_GAME_PORT (where game-1 is
# reached), REMOTE_LOBBY_URL (the lobby's server list).
# Test player names carry RUN_ID (remote-<RUN_ID>-<n>). Read-only towards the
# lobby; starts no server.

_remote_values() {
  python3 - "${DEPLOY_ENVS_DIR:-$REPO_ROOT/deploy/envs}/$REMOTE_ENV.json" <<'PY'
import json, sys
v = json.load(open(sys.argv[1]))
print(v["internal_ip"], v["public_ip"], v["base_port"], v["name_prefix"].replace(" ", "\x1f"), v["management_api_url"])
PY
}

remote_setup() {
  case $REMOTE_ENV in staging | prod) ;; *) echo "remote: env must be staging or prod, got '$REMOTE_ENV'" >&2; return 1 ;; esac
  local internal public base prefix mgmt
  read -r internal public base prefix mgmt <<<"$(_remote_values)"
  R_PUBLIC_IP=$public
  R_BASE=$base
  R_PREFIX=${prefix//$'\x1f'/ }
  R_HOST=${REMOTE_GAME_HOST:-$([ "$REMOTE_PUBLIC" = 1 ] && echo "$public" || echo "$internal")}
  R_PORT=${REMOTE_GAME_PORT:-$base}
  R_LOBBY=${REMOTE_LOBBY_URL:-${mgmt%/}/servers}
  echo "remote $REMOTE_ENV: game-1 at $R_HOST:$R_PORT, lobby $R_LOBBY"
}

remote_probe() {
  python3 - "$R_HOST" "$R_PORT" <<'PY'
import base64, os, socket, sys
host, port = sys.argv[1], int(sys.argv[2])
key = base64.b64encode(os.urandom(16)).decode()
req = (f"GET /game HTTP/1.1\r\nHost: {host}:{port}\r\nUpgrade: websocket\r\nConnection: Upgrade\r\n"
       f"Sec-WebSocket-Key: {key}\r\nSec-WebSocket-Version: 13\r\n\r\n")
with socket.create_connection((host, port), timeout=5) as s:
    s.settimeout(5)
    s.sendall(req.encode())
    line = s.recv(1024).split(b"\r\n", 1)[0].decode(errors="replace")
print(f"{host}:{port} answered {line!r}")
sys.exit(0 if line.startswith("HTTP/1.1 101") else 1)
PY
}

remote_smoke() {
  python3 "$REPO_ROOT/loadtest/smoke/protocol_smoke.py" --url "ws://$R_HOST:$R_PORT/game" \
    --name-prefix "remote-$RUN_ID" --timeout 30
}

remote_game() {
  python3 "$REPO_ROOT/loadtest/smoke/protocol_smoke.py" --url "ws://$R_HOST:$R_PORT/game" --game \
    --name-prefix "remote-$RUN_ID-g" --timeout 180
}

remote_lobby() {
  local want="$R_PREFIX #1|ws://$R_PUBLIC_IP:$R_BASE" found
  found=$(python3 - "$R_LOBBY" "$R_PREFIX #1" <<'PY'
import json, sys, urllib.request
with urllib.request.urlopen(sys.argv[1], timeout=10) as r:  # noqa: S310 (configured lobby URL)
    data = json.loads(r.read(1024 * 1024))
print(" ".join(f"{e.get('name')}|{e.get('uri')}" for e in data if isinstance(e, dict) and e.get("name") == sys.argv[2]))
PY
)
  echo "lobby entries named $R_PREFIX #1: ${found:-none}"
  # anyone can add entries with our name (LobbySpoofing alerts on those); ours must be there
  case " $found " in
    *" $want "*) echo "found $want" ;;
    *) expect_eq "lobby entry of game-1 (among the entries with its name)" "$want" "$found" ;;
  esac
}

level_remote() {
  check remote-setup remote_setup
  remote_setup >/dev/null || true
  check remote-probe remote_probe
  check remote-smoke remote_smoke
  [ "$REMOTE_ENV" = staging ] && check remote-game remote_game
  check remote-lobby remote_lobby
}
