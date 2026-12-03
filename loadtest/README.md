# Load and abuse tests

Three [k6](https://k6.io) scripts in `loadtest/k6/` (k6 1.0 or newer) and the
protocol smoke test in `loadtest/smoke/`.

| Script | What it does |
|---|---|
| `k6/game.js` | Real legal turns, the move-response SLO (p95 < 200 ms). |
| `k6/flood.js` | 200 connections from one address to one port: at most the per-IP limit gets in, another port still serves. |
| `k6/malformed.js` | Invalid JSON, unknown type, no type, a 1 MB frame: records the reaction, the container must stay up. |

## Running k6

`tests/lib/tools.sh` has a `k6` function: the native binary if it is 1.0 or newer,
otherwise the pinned `grafana/k6` image on the host network (so `127.0.0.1` ports
work). It sees the repo read-write at its own path, so **write summaries under the
repo** (for example `tests/out/`, which is git-ignored). Without the helper, any k6
>= 1.0 works: `k6 run ...`. The helper prints the k6 version (or the image with its
digest) to stderr at the start of every `run`; copy it into the evidence file.

```sh
source tests/lib/tools.sh
k6 run --summary-export tests/out/k6-game.json -e GAMES=2 loadtest/k6/game.js
```

k6 exits with 99 when a threshold fails, so the scripts work in CI as they are.

## Locally

The local stack is Traefik on `127.0.0.1:9082` and `9083`, two game containers,
the fake lobby and Postgres (Compose project `s2t-stack`, `tests/levels/stack.sh`).
`tests/check.sh` removes it when it ends; to keep it for these scripts, source
`tests/lib/common.sh`, `tests/lib/tools.sh` and `tests/levels/stack.sh` in a
shell with `REPO_ROOT` set, set `STACK_ENV_DIR` to an empty directory and call
`stack_db_migrate` and `stack_up`. Then:

```sh
source tests/lib/tools.sh
mkdir -p tests/out

# P-00: two games of two players for 60 s, one on each game port
k6 run --summary-export tests/out/p00.json -e GAMES=2 -e DURATION=60 loadtest/k6/game.js

# S-01: flood port 9082 with 200 connections, a normal client on 9083
k6 run --summary-export tests/out/s01.json -e PORT=9082 -e OTHER_PORT=9083 loadtest/k6/flood.js

# S-02: malformed input against 9082
k6 run --summary-export tests/out/s02.json -e PORT=9082 loadtest/k6/malformed.js
```

Locally every connection reaches Traefik from the same address (the Docker
bridge), so all local clients share one per-IP counter per game port: run the
scripts one after another, never next to a smoke test, and let `flood.js` finish
(10 s) before the next one starts. After `flood.js` or `malformed.js`, check that
the containers did not restart: `docker ps` and
`docker inspect -f '{{.RestartCount}}' <container>`.

`tests/check.sh full` runs `game.js` with one game for 60 s as its `full-load-k6`
check.

## Settings

All scripts take `-e KEY=VALUE`:

| Variable | Scripts | Meaning (default) |
|---|---|---|
| `TARGET` | all | host or IP (`127.0.0.1`) |
| `PORTS` | game | game ports, comma separated (`9082,9083`); game g uses port number `(g-1) mod count` |
| `PORT`, `OTHER_PORT` | flood | flooded port (`9082`) and a second one for the normal client (`9083`; `none` skips it) |
| `PORT` | malformed | game port (`9082`) |
| `GAMES` | game | number of games (`2`) |
| `PLAYERS` | game | players per game, 2 to 4 (`2`) |
| `DURATION` | game | seconds each game is played (`60`); also the game's configured length |
| `ROTATIONS` | game | `ROTATE_TILE` commands per turn (`1`); raising it raises the message rate (stress mode, P-04) |
| `START_GAP_MS` | game | pause between the starts of the players (`250`) |
| `CONNECTIONS`, `LIMIT`, `HOLD` | flood | flood size (`200`), the per-IP limit that must hold (`5`), seconds a connection is held (`10`) |
| `WAIT_MS`, `SIZE` | malformed | wait per reaction (`3000`), oversized frame in bytes (`1048576`) |
| `SCHEME`, `WS_PATH` | all | `ws` or `wss` (`ws`), `/game` |

### What `game.js` plays

One VU is one player: `k6-<game>-<i>`. The admin starts the game (7x7, no bonuses,
`gameDurationInSeconds` = `DURATION`) when the lobby lists `PLAYERS` players. A
turn is `ROTATE_TILE` x `ROTATIONS`, `PUSH_TILE` column 1 `DOWN` (always the same
push, so never the reverse of the previous one), then `MOVE_PAWN` onto the
player's own position. `move_response_ms` is the time from each command to the
next `GAME_STATE_UPDATE`. The server ends a game only when a player is home with
all treasures, so the players simply stop after `DURATION`. An `ACTION_ERROR`
counts in `turn_errors` and `error_rate`; the player then leaves that turn to the
server's turn timer (120 s). `TOGGLE_AI` is not used.

This is a closed loop: every player answers as soon as it can, about 350 turns a
second per two games through one 0.5-CPU container each, far more than people
play. Players of one game are on one port, so `PLAYERS` per game must stay within
the per-IP limit when everything comes from one address (5 per game port).

Thresholds (the script fails with exit code 99 otherwise): `move_response_ms`
p(95) < 200, `ws_connecting` p(95) < 1000, `error_rate` < 1 %, and at least one
turn played (so a script that plays nothing cannot pass).

## Against staging or production

Prerequisites: the VPN (the game ports are open to `10.98.0.0/16` only) and the
public address `<s2-ip>` (`deploy/envs/*.json`). The players are named
`k6-<game>-<i>`, distinct from the smoke tests' `smoke-...` names that the log
checks look for.

```sh
# staging: one game port (9182)
k6 run --summary-export tests/out/staging-game.json \
  -e TARGET=<s2-ip> -e PORTS=9182 -e GAMES=1 -e DURATION=120 loadtest/k6/game.js

# S-11 / S-12 on staging
k6 run -e TARGET=<s2-ip> -e PORT=9182 -e OTHER_PORT=none -e LIMIT=5 loadtest/k6/flood.js
k6 run -e TARGET=<s2-ip> -e PORT=9182 loadtest/k6/malformed.js
```

Staging has one game port, so there is no second router for the normal client:
the commands above skip that part (`OTHER_PORT=none`) and check only that at most
`LIMIT` connections get in.

Production load runs are announced to the team first. They use real game
capacity: a game on every port in use blocks players. Run them in a window with
no players, and look at Grafana (SLO dashboard) while they run.

### P-01 to P-03: two laptops

The goal is 10 games of 4 players on production, p95 < 200 ms, the median of 3
runs. One laptop has one source address, and the per-IP limit is 5 connections per
game port, so 4 players of one game fit but a second game on the same port from
the same address would not; with 10 ports and 10 games each port gets one game
(4 connections). Real client addresses also matter for the limit itself (S-03).

Split the games between two laptops, each on the VPN with its own address:

```sh
# laptop A: games on ports 9082-9086
k6 run --summary-export tests/out/p01-A.json \
  -e TARGET=<s2-ip> -e PORTS=9082,9083,9084,9085,9086 -e GAMES=5 -e PLAYERS=4 \
  -e DURATION=300 loadtest/k6/game.js

# laptop B: games on ports 9087-9091, started within a few seconds of A
k6 run --summary-export tests/out/p01-B.json \
  -e TARGET=<s2-ip> -e PORTS=9087,9088,9089,9090,9091 -e GAMES=5 -e PLAYERS=4 \
  -e DURATION=300 loadtest/k6/game.js
```

Names are `k6-<game>-<i>` on both laptops: game numbers repeat, but a name only
has to be unique within a lobby, and each laptop has its own ports. Report both
laptops' `move_response_ms` p(95); the run passes when both are under 200 ms.
Repeat three times and report all three with the median. The load generators
share the VPN and the laptops' CPUs; watch k6's own CPU (`top`), a saturated
laptop inflates the latency it measures.

For P-04 (stress) raise `ROTATIONS` from run to run (`1`, `2`, `4`, `8`, ...) until
p95 passes 200 ms or errors exceed 1 %; the last passing and the first failing
value are the breaking point.
