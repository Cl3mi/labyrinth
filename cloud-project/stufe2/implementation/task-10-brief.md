### Task 10: Local end-to-end and fault injection

**Files:** Create `tests/faults/{kill_container.sh,db_down_midgame.sh,db_down_at_start.sh,lobby_unreachable.sh,log_flood.sh,lobby_spoof.sh,hung_container.sh,lobby_restart.sh}`, `tests/levels/faults.sh`. Modify `deploy/local/README.md`.

Runs after Task 11 (F-05 and M-01 use `game.js`). F-01 is automated by reconnecting
with the old token, the message the real client sends; `protocol_smoke.py` may gain
that option, with tests.

Each fault script prints the measured times and writes an evidence file. Everything
runs against the fake lobby with `SERVER_PUBLICHOST=<laptop LAN IP>`, and the real
client uses `http://<laptop>:8080` as its lobby. The client builds its lobby access
with the same generated `ServersApi`, so plain HTTP works.

The local override comes from Task 6 (bridge network, INFO logging) and has the db,
agents and ops stacks since Tasks 7–9. Scripts need Linux or WSL2.

- [ ] **Step 1: E2E-01.** All stacks up locally (app with 2 instances, db, agents, ops) → the real client sees `Team02 Local #1` → a 2-player game to `GAME_OVER` → a `player_result` row exists and has no `username` column.
- [ ] **Step 2: F-01.** `kill_container.sh game-1` mid-game, 3 runs. Pass: the client reconnects automatically, the same game continues, < 12 s. Negative control: one run with Docker's default healthcheck interval fails.
- [ ] **Step 3: F-02.** Stop Postgres mid-game: the game continues; `TargetDown` (postgres-exporter) fires; the next game is recorded after the restart.
- [ ] **Step 4: F-03.** Postgres down, restart game-1: healthy < 15 s with no restart loop, games playable; persistence resumes once Postgres is back. Negative control: `SPRING_FLYWAY_ENABLED=true` → crash loop.
- [ ] **Step 5: F-04.** Stop the fake lobby: running games continue, the autoscaler starts and stops nothing, `labyrinth_lobby_up 0`.
- [ ] **Step 5b: F-04b.** Restart the fake lobby with `--hang` during a game in which one player idles. Pass:
  - the 120 s turn timer still fires and passes the turn (with at most a few
    seconds of delay);
  - a disconnected player is still converted to AI after ~30 s;
  - heartbeat errors appear in the log.

  Negative control: without the two `sun.net` timeout properties, the turn timer
  never fires. That is the shared-scheduler effect from DESIGN §3.1.
- [ ] **Step 6: F-05.** `log_flood.sh` sends 1000 malformed messages/s for 5 min to game-1. Pass:
  - game-2 p95 < 200 ms (k6 `GAMES=1` in parallel);
  - growth of the ops data directory < 200 MB;
  - no Prometheus scrape gap;
  - `LogsDropped` fires.

  Negative control: Alloy limits off → unbounded growth.
- [ ] **Step 7: F-06.** Restart game-1 with `LABYRINTH_RESTORE_MAX_SNAPSHOT_AGE=1s` after a kill → the game is aborted cleanly and the server is healthy.
- [ ] **Step 7b: F-12.** `lobby_restart.sh`: two smoke players join game-1, no game started, `docker restart game-1`. Pass: reconnect with the old token → `ACTION_ERROR` `PLAYER_NOT_FOUND`; `CONNECT` with a name → both in `LOBBY_STATE` again. Do it once with the real client and note what the player sees (for RUNBOOK and DATENSCHUTZ).
- [ ] **Step 8: F-07.** `lobby_spoof.sh` injects an idle duplicate (same name and URI) and a foreign-URI entry for game-1 while it is in a game. The autoscaler doesn't stop it within 10 min, `rollout.py --dry-run` doesn't pick it, and `LobbySpoofing` fires. Negative control: the open-connections check disabled → it is stopped.
- [ ] **Step 9: F-08.** `hung_container.sh game-2` (`docker pause`) → `ContainerUnhealthy` fires, and the autoscaler restarts it in < 90 s.
- [ ] **Step 10: M-01.** 10 instances, 2 games via k6 + 8 idle, `docker stats` peak → still within the M-00 criterion.
- [ ] **Step 11: O-01, O-02.** `docker stop game-2` → `GameInstanceDown` on a test ntfy topic (phone). With Traefik still up, the probe fails (TCP to Traefik would stay green).
- [ ] **Step 12: G-01 local.** After a game with players `Alice` and `Bob`, Loki search for `Alice|Bob|10\.98\.` → 0 hits. The same search over `docker logs` → hits (negative control).
- [ ] **Step 12b: Level `faults`.** Register every fault script in `tests/levels/faults.sh`; `tests/check.sh faults` → PASS.
- [ ] **Step 13: Commit** `"Local end-to-end and fault injection"`

