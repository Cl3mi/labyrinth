# Local app stack

The production app stack (`deploy/app/compose.yml`: Traefik in front of the game
containers) on a laptop, with `compose.override.yml` on top:

- Traefik on the `labyrinth` bridge network instead of the host network (Docker
  Desktop on Windows and macOS has no Linux-style `network_mode: host`);
- game ports 9082–9091, the Traefik API (`127.0.0.1:8088`, used by
  `tests/debug/collect.sh`) and the metrics (`127.0.0.1:8899`) published on
  **127.0.0.1 only**;
- the fake lobby (`tools/fake-lobby`, `--allow-inject`) on `127.0.0.1:8080`. Every
  game container registers there, never in the shared lobby;
- the game server logs at INFO and uses its built-in in-memory database (data is
  lost when the container stops);
- `game-3` … `game-10` only start when named (or with `--profile more`), so a
  plain `up -d` doesn't start ten JVMs.

Scripts need Linux or WSL2, Docker with Compose ≥ 2.24 and Python 3.

## Start, use, stop

```bash
# image (or let tests/check.sh image build it)
docker build -f Labyrinth.Server/Dockerfile -t labyrinth-server:dev .

# env file: local values from deploy/envs/local.json, a throwaway DB password;
# the digest is the local image's ID (the override runs the image by tag)
DB_APP_PASSWORD=local-only python3 deploy/scripts/render_env.py local app \
  --digest "$(docker image inspect -f '{{.Id}}' labyrinth-server:dev)" > /tmp/local.app.env

C="docker compose -p s2t-stack --env-file /tmp/local.app.env \
  -f deploy/app/compose.yml -f deploy/local/compose.override.yml"
$C up -d --wait traefik fake-lobby game-1 game-2

python3 loadtest/smoke/protocol_smoke.py --url ws://127.0.0.1:9082/game --players 2 --game
curl -s http://127.0.0.1:8080/servers          # Team02 Local #1 / #2
curl -s http://127.0.0.1:8088/api/http/routers # Traefik routers

$C down -v
```

`tests/check.sh stack` does all of this (and more) and cleans up afterwards.

## Real game client from the LAN (opt-in)

By default nothing is reachable from outside the laptop. To let the real client
(on this laptop or another machine in the same LAN) join, add
`compose.lan.yml` and set `LAN_IP` to the laptop's LAN address. It also
publishes game ports 9082/9083 and the fake lobby on that address, and the game
servers announce `ws://$LAN_IP:<port>`:

```bash
LAN_IP=<laptop LAN address> $C -f deploy/local/compose.lan.yml up -d traefik fake-lobby game-1 game-2
# client: lobby URL http://<laptop LAN address>:8080
```

Don't commit a real LAN address anywhere. `tests/security/compose_audit.py`
flags `compose.lan.yml` on purpose: on a server a port published on a
non-loopback address would bypass the host firewall.

## Things to know

- Locally every client reaches Traefik from the bridge gateway, so the per-IP
  limits (5 concurrent connections per game port, 5 handshakes/s) count **all**
  local clients together. Close test connections before the next test.
- The `labyrinth` network uses the fixed subnet `172.30.82.0/24` (Traefik
  addresses game N as `172.30.82.(10+N)`). If Docker reports a pool overlap,
  another network on the laptop uses that range.
- Game ports 9082–9091 and 8080, 8088, 8899 must be free on 127.0.0.1.
