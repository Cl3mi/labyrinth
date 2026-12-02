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

## Fault tests

`tests/faults/` holds one script per fault (IDs as in
`cloud-project/stufe2/evidence/INDEX.md`). Each script prints its measured times,
appends a run block to `cloud-project/stufe2/evidence/<YYYY-MM-DD>_<ID>.txt`
(`EVIDENCE_DIR` overrides the directory), runs its negative control and puts the
stack back into its baseline at the end (game-1/2 as Compose defines them and
healthy, Postgres and the fake lobby up).

| Script | ID | What it does |
|---|---|---|
| `e2e_game.sh` | E2E-01 (automated part) | lobby entry, game through Traefik, DB rows |
| `kill_container.sh [game-1]` | F-01 | crash mid-game (SIGSEGV to the JVM), 3 runs under load, reconnect with the old token |
| `kill_container.sh --stale-snapshot` | F-06 | restart with `LABYRINTH_RESTORE_MAX_SNAPSHOT_AGE=1s` |
| `db_down_midgame.sh` | F-02 | Postgres stopped during a game |
| `db_down_at_start.sh` | F-03 | game-1 starts without Postgres |
| `lobby_unreachable.sh down\|hang` | F-04, F-04b | lobby stopped; lobby that never answers |
| `log_flood.sh` | F-05 | 1000 invalid frames/s for 300 s next to a k6 game |
| `lobby_spoof.sh` | F-07 | spoofed lobby entries, autoscaler every 30 s for 600 s |
| `hung_container.sh [game-2]` | F-08 | `docker pause` and SIGSTOP, autoscaler heals < 90 s |
| `lobby_restart.sh` | F-12 | restart while two players wait in the lobby |
| `instance_down.sh [game-2]` | O-01, O-02 | game stopped behind a running Traefik |
| `log_privacy.sh` | G-01 | game of Alice and Bob, Loki search |
| `ten_instances.sh` | M-01 | ten game containers, two in a game |

```bash
tests/check.sh faults --only        # brings the stack up, runs all, removes it (about 50 min, budget 60 min)
tests/check.sh faults               # the whole chain unit ... full, then faults

# one script against a stack that stays up between runs
FAULTS_KEEP_STACK=1 tests/faults/e2e_game.sh     # prints: export STACK_ENV_DIR=/tmp/...
export STACK_ENV_DIR=/tmp/...
tests/faults/kill_container.sh game-1
EVIDENCE_DIR=/tmp/ev tests/faults/log_flood.sh   # trial run: evidence elsewhere
# at the end: unset FAULTS_KEEP_STACK and run one more script, or
# docker compose -p s2t-stack down -v && rm -rf "$STACK_ENV_DIR"
```

Shorter variants for a quick loop (not for evidence): `F05_SECONDS=60`,
`F07_SECONDS=360` (LobbySpoofing needs 5 min), `F01_RUNS=1`, `F03_OBSERVE=20`.
The scripts run the autoscaler of `deploy/app/autoscaler` against this stack
(`COMPOSE_FILE`/`COMPOSE_ENV_FILES` point its `docker compose -p s2t-stack` calls
at the stack's files); `--dry-run` where a fault must not change anything.
M-01 needs about 1.5 GB more memory; it stops with a partial result when less
than 600 MiB is available.

## Manual steps with the real client

These need a person and are not part of `tests/check.sh`. Start the stack with
`compose.lan.yml` (see above) so the client reaches it, and set the client's
lobby URL to `http://<laptop LAN address>:8080`. Note what you see in the
matching evidence file (`cloud-project/stufe2/evidence/<date>_<ID>.txt`, a
"Manual run" block: time, client version, observation).

1. **E2E-01:** the server browser lists `Team02 Local #1`; two clients (two
   machines, or two client instances with different names) play a game to the
   end screen. Then
   `docker exec s2t-stack-pg psql -U postgres -d labyrinth -c '\d player_result'`
   (no `username` column) and
   `... -c "SELECT status, (SELECT count(*) FROM player_result r WHERE r.game_id = g.id) FROM game g ORDER BY started_at DESC LIMIT 1"`.
2. **F-01 with the client:** during that kind of game,
   `docker exec s2t-stack-game-1-1 bash -c 'kill -SEGV 1'`. Expected: the client
   shows its reconnect notice, no manual dialog, and the same game continues
   within about 16 s.
3. **F-12 with the client:** two clients in the lobby, no game started,
   `docker restart s2t-stack-game-1-1`. Note exactly what the player sees
   (message, whether the name is kept, whether they are back in the lobby without
   clicking): the runbook and the privacy notes describe it.
4. **O-01 on a phone:** only with a test ntfy topic that is not the production
   one, on staging (the local stack never contacts ntfy.sh).
