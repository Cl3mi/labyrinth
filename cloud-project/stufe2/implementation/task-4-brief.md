### Task 4: Container image, protocol smoke, start-time and memory gates

**Files:** Create `Labyrinth.Server/Dockerfile`, `.dockerignore` (context = repo root), `loadtest/smoke/protocol_smoke.py`, `loadtest/smoke/test_protocol_smoke.py`, `tests/gates/start_time.sh`, `tests/gates/memory.sh`, `tests/lib/db_assert.sh`, `tests/levels/image.sh`. Modify `tests/debug/collect.sh` (container, Postgres), `Labyrinth.Server/DOCKER_DEPLOYMENT.md`: replace the outdated `docker run -p 8082:8082` instructions with a pointer to the new Dockerfile and `deploy/`, so the docs don't contradict the new setup.

**Interfaces:**
- **Image:**
  - non-root uid `10001`, entrypoint `java -jar /app/app.jar`;
  - works with `--read-only --tmpfs /tmp`;
  - healthcheck per Global Constraints, using `curl` or `wget` if the base image
    has one, otherwise bash `/dev/tcp`;
  - optional CDS archive `/app/app.jsa` from a build-time training run
    (`-XX:ArchiveClassesAtExit`, `-Dspring.context.exit=onRefresh`), kept only if
    ST-00 improves by ≥ 30 %.
- **Smoke client:** `protocol_smoke.py --url ws://HOST:PORT/game --players 2 [--game] [--name-prefix P] [--timeout S] [-v]`.
  - Minimal RFC 6455 client from the standard library (handshake, masked text
    frames).
  - Default scenario: exit 0 if each player gets `CONNECT_ACK`, both see each other
    in `LOBBY_STATE`, and `DISCONNECT` leaves the lobby empty. Same scenario as the
    Stage 1 protocol test of 11.11.
  - `--game`: the admin sends `START_GAME` `{boardSize:{rows:7,cols:7},
    treasureCardCount:<players>, totalBonusCount:0}` (1 treasure each). Each player
    plays its first turn as the minimal legal turn (`PUSH_TILE` column 1 `DOWN`,
    `MOVE_PAWN` to its own position) and then sends `TOGGLE_AI`, so the AI plays its
    later turns. Exit 0 on `GAME_OVER` within `--timeout` (default 300 s). The
    server ends a game only when a player is home with all treasures, and the turn
    time is fixed at 120 s, so a real move is needed for the first turn.
  - `-v` prints every frame sent and received with time and player; on a failure the
    last 20 frames are printed anyway.
  - Player names are `<name-prefix>-<n>`, default `smoke-$RUN_ID`.
  - Reused by Tasks 6, 7, 10, 13 and 17.
- **`tests/lib/db_assert.sh`** (`psql` in the Postgres container):
  - `assert_latest_game_running <instance-id>`: status `IN_GAME`, snapshot row
    present;
  - `assert_latest_game_finished <instance-id> <players>`: `FINISHED`, no snapshot,
    one `player_result` row per player;
  - `assert_no_username_column`.
- **Gate scripts:**
  - `start_time.sh <cpus>` prints seconds from `docker run` → healthy →
    `protocol_smoke` success, 3 runs.
  - `memory.sh` prints peak RSS idle and during a 2-player game.

- [ ] **Step 1: Write** the multi-stage Dockerfile. Build stage `maven:3.9-eclipse-temurin-25` (install Contracts and ManagementClient, `package -DskipTests` server); runtime `eclipse-temurin:25-jre-noble`, pinned by digest.
- [ ] **Step 2: Verify:**
  - `hadolint` clean;
  - `docker build -f Labyrinth.Server/Dockerfile -t labyrinth-server:dev .`;
  - run with `--read-only --tmpfs /tmp --cap-drop ALL --security-opt no-new-privileges`, the App values and the fake lobby → health `healthy`, `id -u` = `10001`;
  - `protocol_smoke.py` → exit 0, and the server shows up in the fake lobby;
  - `trivy image --severity CRITICAL --exit-code 1` → 0.
- [ ] **Step 3: Gate ST-00.** Run `start_time.sh 1.0` and `start_time.sh 0.5`, with and without CDS. Pass: median < 12 s at the chosen CPU limit (the negative control is 0.25). Record the values, then choose `cpus` and CDS. Evidence `ST-00`.
- [ ] **Step 3b: C1-only.** Measure `-XX:TieredStopAtLevel=1` the same way, plus the duration of an AI turn and `P-00` p95 with and without it. Keep it only if the start time improves and neither the AI turn nor p95 gets more than 20 % slower.
- [ ] **Step 4: Gate M-00.** Run `memory.sh` with the planned JVM flags and `mem_limit 300m`. Also record Metaspace after a full game from `/actuator/prometheus` (`jvm_memory_used_bytes{area="nonheap",id="Metaspace"}`); the JRE has no `jcmd`. Set `-XX:MaxMetaspaceSize` = that value × 1.5. Pass: `10 × peak + 600 MB ≤ 3.6 GB`. If it fails, lower heap/limit within the measured need, or apply the DESIGN §5.2 order. Record the final values in CHANGELOG and the Global Constraints. Evidence `M-00`.
- [ ] **Step 4b: Game path.** `protocol_smoke.py --game -v` against the container with a throwaway Postgres (`SPRING_DATASOURCE_*`, Flyway on) → `GAME_OVER`, then `assert_latest_game_finished <instance-id> 2` and `assert_no_username_column`. 3 runs; record the durations. If no run reaches `GAME_OVER` within 300 s, record why, let `--game` stop after each AI has played 3 turns, and check `assert_latest_game_running` instead. The `GAME_OVER` path is then covered by E2E-01 with the real client.
- [ ] **Step 4c: Level `image`.** `tests/levels/image.sh` with the checks from Steps 2 and 4b; `collect.sh` gains the container and Postgres; `tests/check.sh image` → PASS.
- [ ] **Step 5: Commit** `"Container image, protocol smoke test and start/memory gates"`

