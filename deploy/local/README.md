# Local app stack

The production app stack (`deploy/app/compose.yml`: Traefik in front of the game
containers) and the database as staging runs it (`deploy/db/compose.yml` +
`deploy/db/compose.staging.yml`) on a laptop, with `compose.override.yml` on top:

- Traefik on the `labyrinth` bridge network instead of the host network (Docker
  Desktop on Windows and macOS has no Linux-style `network_mode: host`);
- game ports 9082–9091, the Traefik API (`127.0.0.1:8088`, used by
  `tests/debug/collect.sh`) and the metrics (`127.0.0.1:8899`) published on
  **127.0.0.1 only**;
- the fake lobby (`tools/fake-lobby`, `--allow-inject`) on `127.0.0.1:8080`. Every
  game container registers there, never in the shared lobby;
- Postgres 17 on the `labyrinth` network (no published port), roles from
  `deploy/db/init/01-roles.sh`, data in the named volume `pgdata` (`down -v`
  deletes it). The game containers connect as `labyrinth_app` with Flyway off,
  exactly as in production, so the schema comes from the migration job
  `deploy/db/migrate.sh local`, which must run before the game containers start;
- the game server logs at INFO;
- `game-3` … `game-10` only start when named (or with `--profile more`), so a
  plain `up -d` doesn't start ten JVMs.

- monitoring agents (`deploy/agents`) and the ops stack (`deploy/ops`) in the same
  Compose project, started by name: all on the `labyrinth` network, Prometheus on
  `127.0.0.1:19090` (9090 is a local game port), Alertmanager `127.0.0.1:9093`,
  Loki `127.0.0.1:3100`, Grafana `127.0.0.1:3000`. The game probe goes to
  `traefik:<game port>`, the lobby-exporter polls the fake lobby, Alertmanager
  sends to `webhook-sink` (prints each notification; never ntfy.sh).
  `tests/check.sh full` runs all of it.

Scripts need Linux or WSL2, Docker with Compose ≥ 2.24 and Python 3.

## Start, use, stop

```bash
# image (or let tests/check.sh image build it)
docker build -f Labyrinth.Server/Dockerfile -t labyrinth-server:dev .

# env file: local values from deploy/envs/local.json (app and db role), throwaway
# passwords; the digest is the local image's ID (the override runs the image by tag)
export DB_APP_PASSWORD=local-app DB_OWNER_PASSWORD=local-owner DB_MONITOR_PASSWORD=local-monitor \
  S3_ACCESS_KEY=unused S3_SECRET_KEY=unused NTFY_TOPIC=unused GRAFANA_ADMIN_USER=local-admin GRAFANA_ADMIN_PASSWORD=local-grafana
mkdir -p /tmp/local-textfile /tmp/local-targets
python3 deploy/scripts/render_targets.py /tmp/local-targets local --no-ops
( umask 077
  python3 deploy/scripts/render_env.py local app \
    --digest "$(docker image inspect -f '{{.Id}}' labyrinth-server:dev)"
  python3 deploy/scripts/render_env.py local db
  python3 deploy/scripts/render_env.py local ops
  printf "%s='%s'\n" ALLOY_ENV local ALLOY_VM laptop \
    LOCAL_TEXTFILE_DIR /tmp/local-textfile OPS_TARGETS_DIR /tmp/local-targets ) > /tmp/local.env

export DB_CONTAINER=s2t-stack-pg
C="docker compose -p s2t-stack --env-file /tmp/local.env -f deploy/app/compose.yml \
  -f deploy/db/compose.yml -f deploy/db/compose.staging.yml -f deploy/agents/compose.yml \
  -f deploy/ops/compose.yml -f deploy/local/compose.override.yml"
$C up -d --wait postgres
DB_ENV_FILE=/tmp/local.env deploy/db/migrate.sh local   # migration job (Flyway as labyrinth_owner)
DB_ENV_FILE=/tmp/local.env deploy/db/set_monitor_password.sh local
$C up -d --wait traefik fake-lobby game-1 game-2

python3 loadtest/smoke/protocol_smoke.py --url ws://127.0.0.1:9082/game --players 2 --game
curl -s http://127.0.0.1:8080/servers          # Team02 Local #1 / #2
curl -s http://127.0.0.1:8088/api/http/routers # Traefik routers

# results in the DB (superuser over the container's socket)
docker exec s2t-stack-pg psql -U postgres -d labyrinth -c 'SELECT instance_id, status, ended_at FROM game'

# optional: monitoring (Grafana on http://127.0.0.1:3000 as local-admin)
$C up -d --wait prometheus alertmanager blackbox lobby-exporter loki grafana webhook-sink \
  node-exporter postgres-exporter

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
- Game ports 9082–9091 and 8080, 8088, 8899 (plus 19090, 9093, 3100, 3000 for
  monitoring) must be free on 127.0.0.1.
