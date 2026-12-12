#!/usr/bin/env bash
# Level remote <env> [--public] (outside the chain): checks a deployed environment
# (staging or prod). The pipeline's verify jobs run it on the runner on ops, which
# reaches the app VM's internal address; --public runs it against the public
# address from a laptop on the VPN.
# The instance checked is the first one whose game port answers the WebSocket
# handshake: the autoscaler decides which instances run, game-1 may be stopped
# (12.12.: after a reboot of app-prod only game-2 and game-8 ran).
#   remote-probe   WebSocket handshake on that instance through Traefik answers 101
#   remote-smoke   protocol_smoke.py lobby scenario on it
#   remote-game    staging only: protocol_smoke.py --game to GAME_OVER (never on
#                  prod, where real players may be waiting in a lobby)
#   remote-lobby   the lobby lists "<name prefix> #N" with ws://<public ip>:<port N>
# Values from deploy/envs/<env>.json (DEPLOY_ENVS_DIR replaces the directory).
# Overrides for local tests: REMOTE_GAME_HOST, REMOTE_GAME_PORT (where game-1 is
# reached), REMOTE_LOBBY_URL (the lobby's server list).
# Test player names carry RUN_ID (remote-<RUN_ID>-<n>). Read-only towards the
# lobby; starts no server.

_remote_values() {
  python3 - "${DEPLOY_ENVS_DIR:-$REPO_ROOT/deploy/envs}/$REMOTE_ENV.json" <<'PY'
import json, sys
v = json.load(open(sys.argv[1]))
print(v["internal_ip"], v["public_ip"], v["base_port"], v["instance_count"], v["name_prefix"].replace(" ", "\x1f"),
      v["management_api_url"])
PY
}

remote_setup() {
  case $REMOTE_ENV in staging | prod) ;; *) echo "remote: env must be staging or prod, got '$REMOTE_ENV'" >&2; return 1 ;; esac
  local internal public base count prefix mgmt n
  read -r internal public base count prefix mgmt <<<"$(_remote_values)"
  R_PUBLIC_IP=$public
  R_BASE=$base
  R_PREFIX=${prefix//$'\x1f'/ }
  R_HOST=${REMOTE_GAME_HOST:-$([ "$REMOTE_PUBLIC" = 1 ] && echo "$public" || echo "$internal")}
  R_LOBBY=${REMOTE_LOBBY_URL:-${mgmt%/}/servers}
  # the first running instance; none: instance 1, so its probe fails visibly
  R_N=1
  if [ -z "${REMOTE_GAME_PORT:-}" ]; then
    for ((n = 1; n <= count; n++)); do
      if _probe "$R_HOST" $((base + n - 1)) >/dev/null 2>&1; then R_N=$n; break; fi
    done
  fi
  R_PORT=${REMOTE_GAME_PORT:-$((base + R_N - 1))}
  echo "remote $REMOTE_ENV: game-$R_N at $R_HOST:$R_PORT, lobby $R_LOBBY"
}

remote_probe() { _probe "$R_HOST" "$R_PORT"; }

# _probe <host> <port>: the WebSocket handshake on /game answers 101
_probe() {
  python3 - "$1" "$2" <<'PY'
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
  local want="$R_PREFIX #$R_N|ws://$R_PUBLIC_IP:$((R_BASE + R_N - 1))" found
  found=$(python3 - "$R_LOBBY" "$R_PREFIX #$R_N" <<'PY'
import json, sys, urllib.request
with urllib.request.urlopen(sys.argv[1], timeout=10) as r:  # noqa: S310 (configured lobby URL)
    data = json.loads(r.read(1024 * 1024))
print(" ".join(f"{e.get('name')}|{e.get('uri')}" for e in data if isinstance(e, dict) and e.get("name") == sys.argv[2]))
PY
)
  echo "lobby entries named $R_PREFIX #$R_N: ${found:-none}"
  # anyone can add entries with our name (LobbySpoofing alerts on those); ours must be there
  case " $found " in
    *" $want "*) echo "found $want" ;;
    *) expect_eq "lobby entry of game-$R_N (among the entries with its name)" "$want" "$found" ;;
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
