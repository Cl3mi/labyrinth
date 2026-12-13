# Stage 2 evidence index

Every non-unit verification of Stage 2 has an entry here, written **before** its
first run: goal, what is checked, the pass criterion and the negative control (the
deliberate fault the check must detect) are fixed in advance and are not changed
after seeing results. Evidence files sit next to this index as
`<YYYY-MM-DD>_<test-id>.{txt,json,png}`. Each one holds the command(s), UTC start
and end, environment with git SHA and image digest, the conditions (CPU and memory
limits, instance count, load source and path), the raw output, and pass or fail
against the criterion. Failed runs stay and are listed. SLO measurements use 3 runs
and state all three and the median.

Goal numbers refer to the course's Stage 2 goals (2 = performance and scaling,
11 = cost and capacity).

## Overview: goal → evidence IDs (state 09.12.2026)

What exists today and what is still open. "Done" means an entry below with a
result; "open" means the entry is written (criterion fixed) but has not run. The
first cloud apply has not happened yet, so every cloud check is open. A goal
counts as "erreicht" in the report only when its open checks have passed too;
until then it is "teilweise" with the local evidence.

| Goal | Done (local, or read-only cloud) | Open (cloud) |
|---|---|---|
| 1 Stage 1 untouched (anti-goal) | RC-01, I-05 (baseline, before-p1) | I-05 after every apply |
| 2 Performance | ST-00, P-00, F-09 | P-01..P-03, P-04 |
| 4 Recoverable | F-01, F-02, F-03, F-04b, F-06, F-08, F-10, F-12, R-02 (local), R-08, S-18 (local) | F-11, F-03 staging cold start, R-02 + R-03 staging, S-18 cloud, R-04, R-05 (PASS 13.12.), R-06 (cut list), I-03, F-21..23 |
| 5 Secure | S-01, S-02, S-19, F-05, F-07 | S-03, S-11/S-12, S-13, S-14, S-15, S-16, S-20, S-21; S-22 **failed in part** (required checks not enforced) |
| 6 Data protection | R-07, R-08, G-01 (local), E2E-01 | G-01 prod, G-02 |
| 7 Controlled delivery | C-01, D-03 (local), E2E-01 | C-02, C-03, D-01, S-22 re-run |
| 8 IaC | I-01 (plan only), B-01..B-03, B-05 | I-02, I-03, I-04, S-20 |
| 9 Observable | O-01 (automated part) / O-02, F-04 | O-01 phone, F-11 phone alert |
| 10 Documented | – | D-02 |
| 11 Cost and capacity | M-00, M-01, B-04 | K-01 |
| Containers | ST-00, D-03 (local) | D-03 staging |
| SRE basics | (alert rules: `promtool` unit tests in CI, no evidence entry) | A-01, GD-01 / PM-01 |

The open entries are at the end of this file ("Cloud checks, pre-registered").
How to run the staging ones: `../RUNBOOK.md` ("Staging proof").

## ST-00: container start time

- **Goal:** 2
- **Check:** container start → healthy → routable. Measured with the image gates, without a
  proxy: seconds from `docker run` until the Docker health status is `healthy`, and
  until `protocol_smoke.py` (lobby scenario) has passed against the container
  (`tests/gates/start_time.sh <cpus>`). The Traefik app stack repeats it through Traefik.
- **Pass:** median < 12 s (3 runs) at the planned CPU limit.
- **Negative control:** a run at `cpus 0.25` shows that the check fails (median ≥ 12 s
  or not healthy).
- **Also decided from these runs:**
  - CPU limit: the lowest of 1.0 / 0.5 that passes.
  - CDS archive: kept only if it improves the median by ≥ 30 %.
  - C1-only JIT (`-XX:TieredStopAtLevel=1`): kept only if the start time improves
    and neither an AI turn nor P-00 p95 gets more than 20 % slower. The P-00 part
    waits for the load test (load and abuse tests).
- **Task:** 4, 6
- **Evidence:** `2026-11-29_ST-00.txt`
- **Result 2026-11-29 (image gates):** PASS, median 5.44 s at cpus 0.5 with CDS + C1,
  **provisional**: measured on an idle host only; F-01 and P-00 under load confirm
  0.5 or the limit goes back to 1.0. Synthetic load (4 busy cores): 5.61 s;
  negative control 0.25 → 13.85 s (detected). Earlier session under host load:
  several FAIL runs, kept in the file.
- **P-00 part (load and abuse tests):** C1 stays: median p95 3 ms with and without, mean 11 % and
  throughput 7 % worse with C1, under 20 % (`2026-11-29_P-00.txt`).
- **Addition with the Traefik app stack:** `docker kill` of game container 1 in the
  local stack (restart policy `unless-stopped`, 0.5 CPU); seconds from the kill
  until `protocol_smoke.py` (lobby scenario) passes again through Traefik's
  `game1` entry point. Same pass criterion (< 12 s, median of 3).
- **Result 2026-11-29 (Traefik app stack):** PASS, median 9.70 s (9.70 / 10.28 / 9.48) through
  Traefik at cpus 0.5; negative control 0.25 → 23.77 s (detected). `docker kill`
  does not trigger the restart policy, so the kill runs start the container right
  after the kill; one extra crash run (SIGSEGV to the JVM, restarted by the policy)
  took 10.41 s. Locally the app still migrates an in-memory DB at start (Spring
  7.5–8.8 s vs 4.1 s without), so the margin is about 2 s here.

## M-00: memory per game container

- **Goal:** 11
- **Check:** peak RSS of one game container, idle in the lobby and during a 2-player
  game (`tests/gates/memory.sh`), with the planned JVM flags and `mem_limit 300m`.
  Also records Metaspace after a full game
  (`jvm_memory_used_bytes{area="nonheap",id="Metaspace"}`), which sets
  `-XX:MaxMetaspaceSize` (× 1.5).
- **Pass:** `10 × peak + 600 MB ≤ 3.6 GB`, evaluated in the stricter reading
  `10 × peak[MiB] + 600 ≤ 3600`, i.e. peak ≤ 300 MiB, which is also `mem_limit`.
  Peak = the higher of the JVM process's peak RSS (`VmHWM`) and the container
  cgroup's `memory.peak`.
- **Negative control:** none (measurement).
- **Task:** 4
- **Evidence:** `2026-11-29_M-00.txt`
- **Result 2026-11-29 (image gates):** PASS, peak 158.8 MiB → 2188 MiB ≤ 3600;
  Metaspace 10.4 MiB → `-XX:MaxMetaspaceSize=16m`. The cap assumes the CDS archive
  maps (enforced by `-Xshare:on`) and C1 only; with CDS and C2 Metaspace was
  14.1 MiB, so dropping C1 means re-running `memory.sh` (about 22m).

## F-09: idle client through Traefik

- **Goal:** 2
- **Check:** two players connect through Traefik (local stack, HTTP router on the
  game entry point) and send nothing for 5 min, once in the lobby and once in a
  running game (`loadtest/smoke/idle_client.py [--game] --seconds 300`). Afterwards
  every connection must still carry traffic both ways (lobby: a third player joins
  and both see it; game: each sends a push and gets an answer). Run with Traefik's
  default entry-point `readTimeout` and with `readTimeout: 10s`.
- **Pass:** all connections still open and working after 5 min idle, in the lobby
  and in the game.
- **Negative control:** none; the runs decide the `readTimeout` value (the chosen
  value is one under which upgraded connections are not dropped).
- **Task:** 6
- **Evidence:** `2026-11-29_F-09.txt`
- **Result 2026-11-29 (Traefik app stack):** PASS with both values: default `readTimeout` (60 s)
  and 10 s, lobby and game, all connections open and working after 300 s idle. An
  unfinished handshake is cut after 10.0 s with the 10 s value. Chosen: `10s`.

## S-19: per-IP limit across entry points

- **Goal:** 5
- **Check:** one source address opens WebSocket connections and holds them open,
  first on `game1` up to the `inFlightReq` limit (5) plus one, then on `game2`
  (local stack, all clients from the Docker bridge gateway).
- **Pass:** the semantics are documented: per router (the `game2` connections are
  accepted while `game1` is full) or global (they are refused). Either answer is a
  pass; it fixes how the limit is described and sized.
- **Negative control:** none (documents behaviour). The extra connection on `game1`
  has to be refused, otherwise the limit is not active and the run says nothing.
- **Task:** 6
- **Evidence:** `2026-11-29_S-19.txt`
- **Result 2026-11-29 (Traefik app stack):** **per router.** With `game1` full (5, the 6th
  refused with 429), `game2` accepts 5 more from the same address. `rateLimit` is per
  router too (10 burst on `game1`, then 429; `game2` right after: 5 of 5 accepted).

## R-07: nightly cleanup (data retention)

- **Goal:** 6 (data protection: personal data is kept no longer than needed)
- **Check:** `deploy/db/maintenance.sql` (the first step of the nightly backup job)
  on seeded rows in a local Postgres with the production roles and migrations
  (`tests/db/test_maintenance.sh`), run twice. Seed: games finished 91 d and 89 d
  ago, aborted 100 d ago (each with result rows), running with a 25 h old and a
  1 min old snapshot, plus a running game without a snapshot started 30 h ago, and
  a running game with a fresh snapshot whose `ended_at` is 100 d old (an
  inconsistent row the server never writes; it makes the status filter the only
  thing that protects a running game, so the negative control can show it).
- **Pass:** the 91 d and 100 d games are gone with their results (and
  snapshots); the 89 d game stays; the 25 h game is `ABORTED` with `ended_at` =
  its snapshot time and without snapshot; the 30 h game without snapshot is
  `ABORTED` with `ended_at` = `started_at`; the 1 min game and the guard row are
  untouched; a second run changes nothing (table checksums equal, counts 0).
- **Negative control:** the status filter of the 90-day rule removed → the
  running guard game is deleted, and the check reports it.
- **Task:** 7
- **Evidence:** `2026-11-29_R-07.txt`
- **Result 2026-11-29 (DB stack and backups):** PASS. Run 1: 1 aborted with a stale snapshot, 1
  without snapshot, 2 expired games deleted; every row as expected; run 2: 0/0/0,
  checksums equal. Negative control detected (the guard game was deleted).

## R-08: dump scope and restore of a running game

- **Goal:** 4 (recoverable), 6 (no player names and reconnect tokens in backups)
- **Check:** `tests/backup/test_backup.sh`: a running game (fresh snapshot) is in
  the DB when `deploy/db/backup/backup.sh` runs; the dump is downloaded and
  decrypted, `pg_restore -l` lists its entries; after the restore round trip a
  game server image is started with that game's instance ID against the restored
  DB.
- **Pass:** `pg_restore -l` lists `TABLE public game_snapshot` and no
  `TABLE DATA public game_snapshot`; after the restore `game_snapshot` has 0 rows;
  the server logs `Marking orphaned game <id> as aborted` and the game is
  `ABORTED`.
- **Negative control:** a dump of the same DB without
  `--exclude-table-data=game_snapshot` → `pg_restore -l` shows the
  `TABLE DATA public game_snapshot` entry (the check would see it).
- **Task:** 7
- **Evidence:** `2026-11-29_R-08.txt`
- **Result 2026-11-29 (DB stack and backups):** PASS. TOC: `TABLE public game_snapshot`, no
  `TABLE DATA` for it; 0 snapshot rows after the restore; the server logged
  `Marking orphaned game <id> as aborted`, status `ABORTED`. Negative control
  detected (the unfiltered dump has the `TABLE DATA` entry).

## R-02: backup → download → decrypt → restore (local form)

- **Goal:** 4
- **Check:** local form with the DB stack and backups (`tests/backup/test_backup.sh`): local Postgres
  with the production roles, local RustFS as S3 with Object Lock COMPLIANCE 14 d,
  a throwaway age key pair. Rows → `backup.sh local` → fingerprint
  (`tools/db_fingerprint.sql`) → drop table `player_result` →
  `tools/restore_from_laptop.sh local latest <key> <host>` with the SSH hop replaced
  by a local pipe → fingerprint. Also: backup of an empty DB; a corrupted object.
  The staging run in the cloud repeats it against the real bucket.
- **Pass:** fingerprints of `game` and `player_result` (count + md5 over all rows)
  equal before and after; an empty DB makes `backup.sh` exit ≠ 0 and leaves the
  metric file unchanged; no DB password in any output.
- **Negative control:** a corrupted object (one byte flipped) → `age` refuses,
  the restore is never invoked, the DB is unchanged (fingerprint equal).
- **Task:** 7 (local), 17
- **Evidence:** `2026-11-29_R-02-local.txt`
- **Result 2026-11-29 (DB stack and backups, local form):** PASS. `game` and `player_result`
  fingerprints equal after drop + restore; corrupted object refused by age, restore
  not invoked, DB unchanged (negative control detected); empty DB: exit 1 at the
  cleanup step, metric file unchanged, nothing uploaded; 0 secret hits.

## S-18: Object Lock on the backup bucket

- **Goal:** 4
- **Check:** local form with the DB stack and backups (`tests/backup/test_backup.sh`) against RustFS
  with a bucket configured like `team02-backups` (Object Lock, default retention
  COMPLIANCE 14 d): on an uploaded backup object, delete by version ID; delete by
  version ID with `--bypass-governance-retention`; plain delete; `prune.sh` with
  the age limit set to 0 days. The staging run in the cloud repeats it on the real bucket.
- **Pass:** both version deletes → AccessDenied; the plain delete only creates a
  delete marker and the version is still listed; `prune.sh` logs the refusals and
  exits 0, the versions stay.
- **Negative control:** a governance-mode bucket: the delete with
  `--bypass-governance-retention` succeeds (so the check can tell the modes apart).
- **Task:** 7, 17
- **Evidence:** `2026-11-29_S-18.txt`
- **Result 2026-11-29 (DB stack and backups, local form):** PASS. RustFS 1.0.7: AccessDenied for
  the version delete with and without the bypass header; plain delete = delete
  marker, version kept; `prune.sh` logged the refusal, exit 0. Negative control
  detected (GOVERNANCE: bypass delete succeeded).

## P-00: move-response latency under local load

- **Goal:** 2
- **Check:** `loadtest/k6/game.js GAMES=2` (2 games of 2 players, one on each local
  game port through Traefik, `DURATION=60`, `ROTATIONS=1`). Every player plays legal
  turns (rotate, push column 1 down, move onto its own position) as fast as the
  server answers, so the load is a closed loop, far above what humans produce. The
  trend `move_response_ms` is the time from each command to the next
  `GAME_STATE_UPDATE`. Local stack: 2 game containers at `cpus 0.5`, `mem_limit
  300m`, the planned JVM flags. Also compared with and without
  `-XX:TieredStopAtLevel=1` (C1 only; without it the Metaspace cap becomes 22m).
- **Pass:** thresholds of the script hold in 3 runs, reported with all three and the
  median: `move_response_ms` p(95) < 200 ms, `ws_connecting` p(95) < 1000 ms, error
  rate < 1 %, at least one turn played. C1 stays only if its median p95 is not more
  than 20 % slower than without it (ST-00 rule).
- **Negative control:** none (measurement).
- **Task:** 11
- **Evidence:** `2026-11-29_P-00.txt`
- **Result 2026-11-29 (load and abuse tests):** PASS. With C1 (production flags): p95 3 / 3 / 3
  ms, median 3 ms (fresh stack; a warm stack 3 / 3 / 3); `ws_connecting` p95 at most
  37 ms; 0 errors in 62 000 turns. Without C1: p95 5 / 3 / 2 ms, median 3 ms. C1 is
  0 % slower at the p95, 11 % at the mean and 7 % lower in throughput, under the
  20 % limit (the decision rests on mean and throughput; p95 at 1 ms resolution cannot
  show a 20 % difference at 3 ms): **C1 stays**, the Metaspace cap stays 16m. The p95 resolution is 1 ms.
  `tests/check.sh full` runs one game for 60 s (`full-load-k6`): p95 6 ms, 0 errors.

## S-01: connection flood from one source address

- **Goal:** 5
- **Check:** `loadtest/k6/flood.js`: 200 connections to game port 1 at once from one
  address, held open 10 s; 3 s into the flood a normal client connects to game port
  2 and must get its `CONNECT_ACK`.
- **Pass:** at most 5 (the `inFlightReq` limit) of the 200 handshakes are accepted
  (and at least one, so the target is right); the normal client on the other port is
  served. Other game containers stay healthy.
- **Negative control:** the same flood against a game container directly (no
  Traefik, so no per-IP limit): more than 5 are accepted.
- **Task:** 11, 17 (S-11 repeats it on staging)
- **Evidence:** `2026-11-29_S-01.txt`
- **Result 2026-11-29 (load and abuse tests):** PASS. 5 accepted, 195 refused with 429; the
  normal client on the other port was served; both containers stayed healthy.
  Negative control detected: directly against a game container 106 accepted.

## S-02: malformed input

- **Goal:** 5
- **Check:** `loadtest/k6/malformed.js`: invalid JSON, valid JSON with an unknown
  `type`, JSON without a type, a 1 MB frame, invalid JSON as the first frame. The
  reaction of each is recorded.
- **Pass:** the game container stays up (same container ID, restart count and start
  time before and after, healthy) and serves a normal client afterwards. The
  expected reactions are `ACTION_ERROR`, or close 1009 for the oversized frame;
  anything else is written down as a residual risk.
- **Negative control:** none (records behaviour).
- **Task:** 11, 17 (S-12 repeats it on staging)
- **Evidence:** `2026-11-29_S-02.txt`
- **Result 2026-11-29 (load and abuse tests):** PASS. Invalid JSON, unknown type, missing type,
  invalid JSON before CONNECT: `ACTION_ERROR` (GENERAL), connection stays open.
  1 MB frame: close 1009. Containers unchanged (ID, start time, 0 restarts,
  healthy) and a normal client served. Residual risks in the evidence file: every
  rejected message logs an ERROR stack trace (about 15 KB), no per-connection message
  rate limit.

## Local end-to-end and fault tests

All runs below use the local stack of `tests/check.sh full` (Compose project
`s2t-stack`: Traefik, game-1 and game-2 at `cpus 0.5` / `mem_limit 300m`, Postgres,
fake lobby, agents, ops with the webhook sink instead of ntfy.sh), started by the
scripts in `tests/faults/` or by level `faults`. Every script appends one block per
run to its evidence file and restores the stack afterwards. A crash is simulated
with `docker exec <game> kill -SEGV 1`: the JVM is PID 1, which ignores SIGKILL
from inside its own namespace, while SIGSEGV goes to the JVM's handler, which
aborts the process like a real crash; `docker kill` is not used because Docker
then counts the stop as manual and the restart policy does not apply.

## E2E-01: local game with the whole stack

- **Goal:** 7
- **Check:** all stacks up (app with 2 instances, db, agents, ops). Manual part:
  the real client (lobby URL `http://<laptop>:8080`, `deploy/local/compose.lan.yml`)
  sees `Team02 Local #1` and plays a 2-player game to `GAME_OVER`. Automated part
  (`tests/faults/e2e_game.sh`): the fake lobby lists `Team02 Local #1` with
  `ws://127.0.0.1:9082`; `protocol_smoke.py --game` through Traefik to `GAME_OVER`.
- **Pass:** a `player_result` row per player exists (game `FINISHED`), and
  `player_result` has no `username` column.
- **Negative control:** none.
- **Task:** 10
- **Evidence:** `2026-12-01_E2E-01.txt`, `2026-12-02_E2E-01.txt`
- **Result (local end-to-end and fault tests):** PASS (automated part, 4 of 4 runs): lobby lists `Team02 Local #1` → `ws://127.0.0.1:9082`, game to `GAME_OVER` through Traefik, `FINISHED` with 2 result rows, no `username` column. The run with the real client is still open (manual).

## F-01: game container killed mid-game

- **Goal:** 4
- **Check:** `tests/faults/kill_container.sh game-1`, 3 runs, under load (k6
  `game.js GAMES=1` on game-2 during each run). Two players
  (`protocol_smoke.py --game --reconnect`) have each played one turn and stay
  connected; the JVM of game-1 crashes; the restart policy brings it back, the
  server restores the game from its snapshot. Each player reconnects as the real
  client does (new WebSocket, `CONNECT` with its token; attempts 0.5 s after the
  loss, then after 1, 2, 4, 8 s; after the 5th failed attempt the client shows its
  manual dialog). Measured from the crash: routable again through Traefik (first
  101), healthy, each player's `CONNECT_ACK`.
- **Pass:** per run: routable again < 12 s; both players get `CONNECT_ACK` for
  their own player within the client's 5 attempts (no dialog); the same game (same
  `game` row) continues to `GAME_OVER` and is `FINISHED`; restart count + 1.
  Median of the routable time over the 3 runs < 12 s. The CPU limit 0.5 stays if
  it passes, else it goes back to 1.0.
- **Negative control:** one run with Docker's default healthcheck timing
  (interval 30 s, timeout 30 s, no start period): the brief expects the reconnect
  to fail. Note fixed before the run: Traefik routes by the file provider without
  a health check, so the health status may not gate routing; the run records what
  happens. Extra control that must be detected: `restart: "no"` → the container
  stays down and the client gives up after its 5 attempts.
- **Amendment (fix round 1, before its runs):** the pass criterion is routable
  < 12 s after the crash plus a reconnect without the dialog, i.e. both players
  get `CONNECT_ACK` within the client's 5 attempts (with its backoff of 0.5, 1, 2,
  4, 8 s that is attempt 4 or 5, up to about 16 s after the crash). The asserted
  negative control is `restart: "no"`: not routable within 30 s and the client
  gives up after 5 attempts. The default-healthcheck run is dropped from the
  criteria (informational only, `F01_HC_INFO=1`): Traefik's file provider does
  not gate routing on container health. The routable time still counts from the
  crash, but the routability poll starts only once the crash has taken effect
  (restart count risen or a handshake failed), so a handshake that reaches the
  dying JVM no longer reads as "routable 0.10 s".
- **Task:** 10
- **Evidence:** `2026-12-01_F-01.txt`, `2026-12-02_F-01.txt`
- **Result (local end-to-end and fault tests):** PASS in all 4 level runs (12 crash runs, 0 failed). Final run: routable 6.68 / 8.49 / 7.62 s, median 7.62 s (earlier runs: medians 6.62, 6.51, 6.46 s; a trial on a busier host 11.16 s); healthy about 1 s later; both players back with `CONNECT_ACK` for the same game after 7.6–8.8 s (4th attempt) or 15.6–15.7 s (5th and last attempt, when routable only after 7.5 s); same game `FINISHED`. **cpus 0.5 confirmed.** Negative control Docker default healthcheck timing: not detected in 3 of 4 runs (reconnect works; Traefik routes without a health check, so the health status does not gate routing; the one "detected" run was start-time variance: routable 12.3 s). Extra control `restart: "no"`: detected every time (client gives up after 5 attempts).
- **Result (fix round 1):** PASS in 2 runs of 3 crashes + negative control each (2026-12-02 04:51Z and 05:43Z). Second run, with the k6 load on game-2 now in the evidence (move p95 6–7 ms): routable 6.31 / 7.71 / 6.04 s, median 6.31 s; healthy 7.1–9.0 s; both players `CONNECT_ACK` at attempt 4 after 7.7–7.9 s; same game `FINISHED`; restart count +1. First run: routable 7.78 / 8.23 / 6.26 s, median 7.78 s, attempt 4 after 7.7–8.6 s (the k6 load ran, but a quoting bug in the script printed "no k6 summary"; fixed before the second run, and also the case in all earlier runs). Negative control `restart: "no"`: detected both times (container exited, not routable in 30 s, `GAVE_UP` after 5 attempts). **cpus 0.5 confirmed.**

## F-02: database down mid-game

- **Goal:** 4
- **Check:** `tests/faults/db_down_midgame.sh`: a game runs on game-1
  (`protocol_smoke.py --game`); as soon as the DB has the game `IN_GAME`, Postgres
  is stopped; then started again and a second game is played.
- **Pass:** the game goes on to `GAME_OVER`; an alert about the database reaches
  the webhook sink; after the restart the next game is recorded (`FINISHED`, 2
  result rows). The catalogue named `TargetDown` of postgres-exporter as the alert; a
  check before this entry showed that the exporter keeps answering while Postgres
  is down (`up` 1, `pg_up` 0), so `TargetDown` cannot fire. The alert checked is
  the new `PostgresDown` (`pg_up == 0` for 1 m); the run also records that
  `TargetDown` stays silent.
- **Negative control:** none.
- **Task:** 10
- **Evidence:** `2026-12-01_F-02.txt`, `2026-12-02_F-02.txt`
- **Result (local end-to-end and fault tests):** PASS in the final run: game to `GAME_OVER` with Postgres down; `PostgresDown` at the sink 97–112 s after the stop; `TargetDown` silent (`up` 1, `pg_up` 0); next game `FINISHED` with 2 rows after the restart. The game played during the outage stays `IN_GAME` with its snapshot (its end was never written; the next start of the instance or the nightly cleanup aborts it). The first level run failed on the persistence check (the check waited only 10 s); kept in `2026-12-01_F-02.txt`.

## F-03: database down at container start

- **Goal:** 4
- **Check:** `tests/faults/db_down_at_start.sh`: Postgres stopped, `docker restart`
  of game-1; 60 s observation; a game through Traefik; Postgres started; another
  game.
- **Pass:** game-1 healthy < 15 s after its start, restart count unchanged and
  still healthy after 60 s (no restart loop); the game with the DB down reaches
  `GAME_OVER`; after Postgres is back, the next game is recorded (`FINISHED`, 2
  result rows) without restarting game-1.
- **Negative control:** `SPRING_FLYWAY_ENABLED=true` with the DB down → crash loop
  (restart count rises or never healthy within 60 s).
- **Amendment (fix round 1):** `SPRING_DATASOURCE_HIKARI_CONNECTIONTIMEOUT` is
  3000 (was 5000). The measured start runs while k6 plays one game on game-2 (as
  F-01 does: other games run on the VM); a start on the otherwise idle laptop is
  measured first and recorded for information. Reason, found in the first fix-round
  run (15.44 s, FAIL): on an idle host the CPU governor keeps the clock low, and a
  container limited to 0.5 CPU then needs about 7 CPU-seconds instead of 3 to start
  (a standalone start of the image without DB: 12.6–13.8 s at `cpus 0.5` on the idle
  host, 5.2 s with one other core busy, 3.4 s at `cpus 1.0`, 2.3 s at `cpus 2`). The
  database timeout plays no part: with the database container stopped, the lookup
  fails after about 1 s.
- **Task:** 10
- **Evidence:** `2026-12-01_F-03.txt`, `2026-12-02_F-03.txt`
- **Result (local end-to-end and fault tests):** PASS in the final run: healthy 13.42 s after the start with Postgres down (runs: 14.31, 6.14, 13.32, 14.85, 13.42 s: inside 15 s, little margin), restart count unchanged after 60 s, game playable, next game recorded after Postgres is back. Negative control Flyway on: detected (4–11 restarts in 60 s). Found on the way: `SPRING_DATASOURCE_HIKARI_CONNECTION_TIMEOUT` made Spring call the pool's `getConnection()` while binding, so the app could not start without the database (crash loop even with Flyway off); renamed to `SPRING_DATASOURCE_HIKARI_CONNECTIONTIMEOUT` in `deploy/app/compose.yml`. Locally a game that starts within about 10 s after Postgres returns can lose its record (the JVM caches the failed DNS lookup of the service name; production uses an IP address); two level runs failed on that before the check waited 15 s, kept in the evidence files.
- **Result (fix round 1):** first run (04:29Z, before the amendment, idle host): healthy 15.44 s → FAIL, kept. Second run (04:46Z): healthy **6.97 s** after the start with Postgres down and k6 on game-2 (informational, idle host: 13.93 s); restart count unchanged after 60 s; game with the DB down to `GAME_OVER`; next game recorded once Postgres was back; negative control Flyway on: crash loop (4 restarts in 60 s) → PASS.

## F-04: lobby unreachable

- **Goal:** 9
- **Check:** `tests/faults/lobby_unreachable.sh down`: during a game on game-1 the
  fake lobby is stopped; the autoscaler runs once (`--dry-run`, production values
  `MIN_FREE=2 MIN_RUNNING=2 MAX_INSTANCES=10`).
- **Pass:** the game reaches `GAME_OVER`; the autoscaler reports the lobby
  unreachable and plans no start or stop; `labyrinth_lobby_up` becomes 0. After the
  lobby is back, both servers are listed again.
- **Negative control:** none.
- **Task:** 10
- **Evidence:** `2026-12-01_F-04.txt`, `2026-12-02_F-04.txt`
- **Result (local end-to-end and fault tests):** PASS (4 of 4): game to `GAME_OVER` with the lobby stopped; autoscaler: "lobby unreachable", nothing planned; `labyrinth_lobby_up` 0 after 25–46 s; both entries back after the restart.

## F-04b: lobby hangs (accepts, never answers)

- **Goal:** 4
- **Check:** `tests/faults/lobby_unreachable.sh hang`: a game on game-1 with two
  players; the fake lobby is restarted with `--hang`; player 2 closes its socket
  (server AI takes over; the 30 s cleanup must still run), player 1 stays connected
  and never acts.
- **Pass:** the 120 s turn timer passes player 1's turn with at most 5 s delay;
  the log has the 30 s AI conversion of player 2 (within 40 s of its close) and
  heartbeat errors.
- **Negative control:** game-1 without `-Dsun.net.client.defaultConnectTimeout`
  and `-Dsun.net.client.defaultReadTimeout` → the turn does not pass within 180 s
  (the lobby call blocks the scheduler that runs the turn timer).
- **Task:** 10
- **Evidence:** `2026-12-01_F-04b.txt`, `2026-12-02_F-04b.txt`
- **Result (local end-to-end and fault tests):** PASS (4 of 4): turn passed after 120.0 s (+0.0 s); 30 s AI conversion 30.5–31.2 s after the close; heartbeat errors logged. Negative control without the `sun.net` timeouts: detected every time (turn not passed within 194 s).

## F-05: log flood

- **Goal:** 5
- **Check:** `tests/faults/log_flood.sh`: one connection sends 1000 invalid JSON
  frames/s to game-1 for 300 s (each answered with `ACTION_ERROR` and logged as an
  ERROR with a stack trace, about 44 lines); in parallel k6 `game.js GAMES=1` on
  game-2 for the same 300 s. Measured: k6 summary, growth of the ops volumes
  (Loki, Prometheus, Alertmanager, Grafana), `up` samples of every target, alerts,
  Alloy's own drop counter.
- **Pass (catalogue):** game-2 p95 < 200 ms; ops data growth < 200 MB; no
  Prometheus scrape gap (every target `up` 1 throughout, at least 19 of 20
  samples in the 300 s); `LogsDropped` fires.
- **Known before the run:** `LogsDropped` counts lines Loki refuses. A 60 s
  exploratory flood showed Alloy's per-container limit (50 lines/s) dropping the
  excess before Loki (77 037 lines, reason `ratelimit_drop_stage`) and Loki
  discarding none; Alloy's metrics are not scraped. So `LogsDropped` is expected to
  stay silent in the main run: the run records it as not met (an open monitoring
  gap), and checks instead that the drop is visible in Alloy's own counter. The
  level check passes on the other three criteria and that counter.
- **Negative control:** Alloy without its rate limit, 60 s of the same flood: Loki
  ingestion rate and volume growth per minute far above the main run (at least 5×),
  i.e. growth bounded only by Loki's own limits; whether `LogsDropped` fires then is
  recorded.
- **Amendment (fix round 1):** Prometheus now scrapes Alloy's own metrics (job
  `alloy`, the app VM's address `:12345`; locally `alloy:12345`), keeping only
  `loki_process_dropped_lines_total` and `loki_write_dropped_entries_total`, and
  `LogsDropped` also fires on
  `increase(loki_process_dropped_lines_total{reason="ratelimit_drop_stage"}[10m]) > 0`
  (plus a first-burst term, as for Loki's counter). The run asserts `LogsDropped`
  firing and that Prometheus saw Alloy's drops over the flood window; the state of
  `LogsDropped` before the flood is recorded (an earlier script can leave it firing).
- **Task:** 10
- **Evidence:** `2026-12-01_F-05.txt`, `2026-12-02_F-05.txt`
- **Result (local end-to-end and fault tests):** PASS on the level criteria (4 of 4), **catalogue row not fully met**: 1000 frames/s for 300 s answered 1:1, game-1 stayed healthy; game-2 p95 4 ms; ops volumes +3.4 to +4.8 MiB; no scrape gap (≥ 19 samples per target); Alloy dropped about 710 000 lines (`ratelimit_drop_stage`). `LogsDropped`: **silent** (Loki refused 0 lines) – open gap: Alloy's drops are not visible in Prometheus. Negative control (Alloy limit off, 60 s): Loki ingestion 80 KB/s vs 9 KB/s, growth 6.5 vs 0.9 MiB/min (detected); Loki still discarded nothing (below its 256 KB/s per-stream limit), so `LogsDropped` stayed silent there too.
- **Result (fix round 1):** PASS, catalogue row met: `LogsDropped` none before the flood, **firing** from 05:16:48Z, 17 s after the flood started; Alloy dropped 715 562 lines (`ratelimit_drop_stage`), Prometheus saw +715 521 over the 300 s; Loki refused 0; game-2 p95 4.0 ms; ops volumes +4.0 MiB; no scrape gap (12 targets including `alloy`, 20 samples each). Negative control (Alloy limit off, 60 s): ingestion 80.5 KB/s vs 8.8 KB/s, growth 5.3 vs 0.8 MiB/min → detected.

## F-06: snapshot older than the maximum age

- **Goal:** 4
- **Check:** `tests/faults/kill_container.sh --stale-snapshot game-1`: a game with
  two idle players on game-1 (snapshot row present); `docker kill` (no automatic
  restart); start with `LABYRINTH_RESTORE_MAX_SNAPSHOT_AGE=1s`.
- **Pass:** the game is `ABORTED` with no snapshot row, the log says the snapshot
  is too old, game-1 is healthy, lists in the lobby as `LOBBY`, and a lobby smoke
  passes.
- **Negative control:** none.
- **Task:** 10
- **Evidence:** `2026-12-01_F-06.txt`, `2026-12-02_F-06.txt`
- **Result (local end-to-end and fault tests):** PASS in the final 3 runs: game `ABORTED` without snapshot ("too old to continue"), healthy 5.6–15.2 s after the start, lobby `LOBBY`, smoke passes. The first level run failed only because the killed container's lobby entry had not expired yet (TTL 10 s); the check now waits for it.

## F-07: spoofed lobby entries for an instance in a game

- **Goal:** 5
- **Check:** `tests/faults/lobby_spoof.sh`: two idle players in a game on game-1,
  one open connection on game-2; the fake lobby gets an idle duplicate of
  `Team02 Local #1` (same name and URI, `LOBBY`, 0 players) and a foreign-URI entry
  with that name. The autoscaler runs every 30 s for 600 s with
  `IDLE_BEFORE_STOP=300`, `MIN_FREE=0`, `MIN_RUNNING=1`, `MAX_INSTANCES=2` (with the
  production minimums nothing could ever be stopped on a 2-container stack).
  `rollout.py --dry-run` is checked with the delivery pipeline.
- **Pass:** no tick plans `stop game-1`, game-1 keeps its start time; `LobbySpoofing`
  fires and reaches the webhook sink.
- **Negative control:** the open-connections check disabled (metrics page without
  any connection), `IDLE_BEFORE_STOP=60`: (N1) with the same spoofed lobby, the
  record of whether it is stopped (the busiest matching entry is still the real
  `IN_GAME` one); (N2) with a lobby that reports game-1 idle (an attacker can also
  overwrite the real entry): game-1 is stopped → detected.
- **Task:** 10 (rollout part: 13)
- **Evidence:** `2026-12-02_F-07.txt`
- **Result (local end-to-end and fault tests):** PASS (4 of 4 level runs): 600 s, 20 ticks, no `stop game-1`, same start time; `LobbySpoofing` at the sink (seen at the end of the window, ≈ 600 s after the injection; the alert needs 5 min). Negative control: N1 (connections check off, same spoofed lobby): game-1 not stopped because the busiest matching entry is the real `IN_GAME` one; game-2 (one open connection, lobby idle) was stopped in N1, which shows the connection check is what protects it; N2 (lobby also reports game-1 idle): game-1 stopped → detected. `rollout.py --dry-run`: with the rollout script.
- **Result (fix round 1):** PASS (one run): 600 s, 20 ticks, no `stop game-1`, same start time; `LobbySpoofing` received by the sink **342 s** after the injection (the time is now the sink's own log timestamp, not the time of the check after the 600 s window). Negative control: N1 game-1 not stopped (real `IN_GAME` entry), game-2 stopped; N2 game-1 stopped → detected.
- **Rollout part (delivery pipeline):** `deploy/scripts/test_rollout.py`
  (`test_dry_run_ignores_spoofed_idle_duplicate`, level unit): `rollout.py --dry-run`
  with game-1 in a game (2 open connections, real `IN_GAME` entry) plus an idle
  duplicate (same name and URI, `LOBBY`, 0 players) and a foreign-URI entry with its
  name: game-1 stays pending, nothing is recreated. A lobby entry alone never makes
  an instance drainable (the connection count must be 0 too), the busiest matching
  entry counts, and an unreachable lobby makes every instance wait for `max_wait`
  (`test_lobby_idle_but_connected_not_drained`). On the boot VM
  (`tests/boot/deploy_local.sh`, D-03 run) the same decision with real Traefik
  metrics: with a connected client game-1 is not picked, without it it is.
  **Result:** PASS (unit level; D-03 run below).

## F-08: hung container

- **Goal:** 4
- **Check:** `tests/faults/hung_container.sh game-2`: `docker pause`; the autoscaler
  runs every 30 s from the pause (production values, `MAX_INSTANCES=2`).
- **Pass:** (a) the autoscaler restarts game-2 < 90 s after the pause and it is
  healthy again; (b) `ContainerUnhealthy` fires and reaches the webhook sink. Known
  from the rules: the alert has `for: 2m`, longer than the heal in (a), so (b) is
  run with the autoscaler reporting but not healing (`UNHEALTHY_BEFORE_RESTART=3600`),
  a container that stays hung; (a) records whether the alert went pending.
- **Amendment before the evidence run (from a trial run):** with `docker pause` the
  container is `paused` for Compose; the autoscaler counts it as not running,
  plans `up -d --no-deps`, which fails on a paused container, and never restarts
  it. The run therefore has three parts: (a1) `docker pause`, recorded as it
  behaves (criterion (a) not met for a paused container, an open gap in the
  autoscaler); (a2) SIGSTOP to the JVM (`docker kill --signal=STOP`): the
  container stays `running` and turns unhealthy, like a hung JVM; criterion (a) is
  measured here, and the level check requires the restart and the recovery, while
  the 90 s limit is reported as met or not met (the configuration bounds it:
  healthcheck about 15–20 s + up to one 30 s tick + 60 s); (b) as above, with
  SIGSTOP.
- **Amendment (fix round 1):** the autoscaler counts a `paused` container as
  running and unhealthy and heals it with `compose restart` (which works on a
  paused container), `UNHEALTHY_BEFORE_RESTART` is 30 s (was 60 s), and a tick up
  to 1 s early still counts (timer jitter). Both (a1) `docker pause` and (a2)
  SIGSTOP must now meet (a): restart decided < 90 s after the hang and healthy
  again. Expected worst case for (a2): unhealthy after about 20 s, first tick that
  sees it up to 30 s later, restart 30 s after that (≈ 80 s). The script's ticks
  now run every 30.0 s of wall time like the timer.
- **Negative control:** none.
- **Task:** 10
- **Evidence:** `2026-12-02_F-08.txt`
- **Result (local end-to-end and fault tests):** PASS on the level criteria in the final run, **catalogue row not fully met**: (a1) `docker pause`: never restarted (autoscaler gap, see amendment). (a2) SIGSTOP: unhealthy after 18 s, restart decided after 91.3 s (other runs 89.8 s, 120.0 s, 150.7 s), healthy after 134 s; the 90 s limit is not reliably met: with a 30 s tick and `UNHEALTHY_BEFORE_RESTART=60`, the restart comes 78–108 s after the hang, often one tick later. (b) `ContainerUnhealthy` firing after 165 s, at the sink after 195 s. Two failed level runs (alert-state race between (a2) and (b) in the script) are kept.
- **Result (fix round 1):** PASS, catalogue row met: (a1) `docker pause`: restart decided **30.6 s** after the pause (second tick), healthy again after 45.3 s; (a2) SIGSTOP: unhealthy after 18.1 s, restart decided **60.3 s** after the hang, healthy again after 101.1 s (the stop of a stopped JVM waits the 30 s grace period); (b) `ContainerUnhealthy` firing after 179.9 s, at the sink after 209.3 s.

## F-12: server restart during the lobby

- **Goal:** 4
- **Check:** `tests/faults/lobby_restart.sh`: two players in the lobby of game-1, no
  game started, `docker restart` of game-1; the players reconnect like the real
  client. The real client's view is a manual step.
- **Pass:** the old token gets `ACTION_ERROR` `PLAYER_NOT_FOUND`; `CONNECT` with the
  name (the client's fallback) puts both back into `LOBBY_STATE`.
- **Negative control:** none (pins known behaviour).
- **Task:** 10
- **Evidence:** `2026-12-01_F-12.txt`, `2026-12-02_F-12.txt`
- **Result (local end-to-end and fault tests):** PASS (4 of 4): old token → `ACTION_ERROR` `PLAYER_NOT_FOUND` for both players, `CONNECT` with the name → both in `LOBBY_STATE`. Reconnect after 7.5 s (4th attempt) or 15.7 s (5th and last). Real client observation: open (manual).

## M-01: memory with 10 game containers

- **Goal:** 11
- **Check:** `tests/faults/ten_instances.sh`: game-3 … game-10 started next to
  game-1/2 (all ten at `mem_limit 300m`), k6 `game.js GAMES=2` on game-1/2 for 60 s,
  8 idle; `docker stats` sampled every 2 s, plus each container's cgroup
  `memory.peak` at the end. Aborted with a partial result if less than 600 MiB is
  available on the host before a container starts.
- **Pass:** as M-00: `10 × peak[MiB] + 600 ≤ 3600`, peak = the highest per-container
  peak of the ten.
- **Negative control:** none.
- **Task:** 10
- **Evidence:** `2026-12-02_M-01.txt`
- **Result (local end-to-end and fault tests):** PASS: 10 containers, 2 in a k6 game (thresholds held), 8 idle; highest peak 149.6–154.3 MiB (game-1/2 in game; idle ones about 132 MiB) → 10 × peak + 600 = 2096–2143 MiB ≤ 3600. Laptop had about 5.5 GB available.

## O-01 / O-02: game instance down behind a running Traefik

- **Goal:** 9
- **Check:** `tests/faults/instance_down.sh`: `docker stop game-2`; Traefik stays
  up. The autoscaler file reports both instances running (as it does between its
  ticks). O-01 on a phone with a test ntfy topic is a manual step; locally the
  notification goes to the webhook sink.
- **Pass:** a TCP connect to Traefik's game2 port still succeeds while the
  WebSocket probe of local-2 fails (`probe_success` 0); `GameInstanceDown` for
  local-2 reaches the webhook sink < 2 min after the stop.
- **Negative control:** the TCP connect (what a TCP-only probe would see) stays
  green.
- **Task:** 10, 17
- **Evidence:** `2026-12-02_O-01.txt`
- **Result (local end-to-end and fault tests):** O-02 PASS, O-01 automated part PASS in the final run: TCP to Traefik:9083 green while the probe fails (30.4 s after the stop: Traefik waits its 30 s dial timeout before answering 504 for a stopped container); `GameInstanceDown` at the sink 107.9–112.2 s after the stop (< 120 s, small margin). One failed run: an earlier `GameInstanceDown` for local-2 held the notification back (group_interval 5 m); the level now runs O-01 before the faults that hang game-2. With the autoscaler running, its next tick reports the stopped container (`running` 0) and starts it again, so on a host the alert is for a container that runs but does not answer. Phone: open (manual, staging).
- **Amendment (fix round 1):** Alertmanager sends `severity="critical"` alerts
  (`GameInstanceDown`) after `group_wait` 5 s instead of 30 s (sub-route, same
  receiver, other timings unchanged).
- **Result (fix round 1):** PASS at 05:26Z: TCP to Traefik:9083 green, probe failed 30.5 s after the stop, `GameInstanceDown` received by the sink **90.3 s** after the stop (< 120 s; before: 107.9–112.2 s). One failed run at 05:11Z is kept: it ran right after F-08, whose hang of game-2 had already sent `GameInstanceDown` for local-2, so the new notification waited for the group's 5 min `group_interval` (the order in level `faults` avoids that; run by hand it needs a 5 min gap).

## G-01: no player names or VPN addresses in Loki (local)

- **Goal:** 6
- **Check:** `tests/faults/log_privacy.sh`: a game through Traefik with players
  `Alice` and `Bob`; then a Loki search over this run's game container lines for
  `Alice|Bob|10\.98\.`.
- **Pass:** 0 hits in Loki.
- **Negative control:** the same search over `docker logs` of the game container →
  hits.
- **Task:** 10, 18
- **Evidence:** `2026-12-01_G-01.txt`, `2026-12-02_G-01.txt`
- **Result (local end-to-end and fault tests):** PASS (4 of 4): 0 Loki lines matching `Alice|Bob|10\.98\.`; negative control `docker logs`: 60–127 matching lines (detected).

## Infrastructure as code, local boot tests

The cloud-init of every Stage 2 VM is rendered by the same OpenTofu module the
infrastructure uses (`infra/cloud-init`) and booted locally in QEMU/KVM from the
pinned Ubuntu 24.04 cloud image (`tests/boot/boot_local.sh`), with throwaway test
keys and a blank second disk as data volume. In QEMU's user-mode network the VM
has its real internal address and the laptop appears to it as ops (10.1.2.10), so
SSH and the ufw rules are exercised from the address they are written for (the
ops VM itself sits in a 10.98.0.0/24 network, where the laptop appears as a VPN
client). `tests/check.sh boot` runs all of them, one VM at a time.

## B-01 / B-02 / B-03: boot of the ops, app and db profiles

- **Goal:** 8
- **Check:** `boot_local.sh ops|app|db`, then `tests/boot/assert_host.sh <role>`
  over SSH: cloud-init finished without errors; users (team user with sudo,
  `deploy` in the docker group only, `runner` on ops with neither); no password
  hash for any user; deploy key restricted to `from="10.1.2.10"` without agent,
  port forwarding and pty; effective sshd configuration (`sshd -T`: no password
  or keyboard-interactive login, `PermitRootLogin no`, `AllowUsers` = team users +
  deploy (+ runner)); ufw active, default deny inbound, exactly the expected rule
  set per VM (no 12345 on ops and db-prod); Docker 29 running with json-file
  `max-size 10m`, `max-file 3`, `tag={{.Name}}` and live-restore; `/srv/data`
  mounted from the `team02-data` ext4 volume with the marker `.team02-<vm>`, the
  fstab entry and the stack directories with their owners (ops, db); 1 GiB swap
  (ops, db; none on app-prod); unattended upgrades on; age installed; the
  root-disk metrics timer writes `node_rootfs_*`; the autoscaler directories (app);
  the runner 2.338.2 unpacked and not registered (ops).
  **Amendment (fix round 1), before the run:** `deploy`'s sudo is exactly
  `team02-install-units` without arguments (`sudo -n -l`), anything else and the
  command with an argument are refused; the installer installs and starts a
  valid `labyrinth-*.timer` and refuses a symlink and a foreign unit name. The
  user data is booted gzipped, as the instances get it.
  **Amendment (handover fix round, 08.12.), before the run:** the console login
  screen file `/etc/issue.d/team02-hostkey.issue` (mode 0644) holds an ED25519
  line whose fingerprint equals that of the key the VM presents on its SSH port,
  read from the host side with `ssh-keyscan`; on ops `config.sh --version` runs as
  `runner` from `/opt/actions-runner` and prints 2.338.2, and `svc.sh` is present.
  Run 20261208T220730Z failed on that last check: before registration there is no
  `svc.sh`, `config.sh` writes it from `bin/systemd.svc.sh.template` (seen on a
  booted ops VM); the check now looks for the template. Every other check of that
  run passed.
- **Pass:** every check of `assert_host.sh` passes (B-01 ops, B-02 app, B-03 db).
- **Negative control:** none separate; F-10 is the negative case of the data volume.
- **Task:** 12
- **Evidence:** `2026-12-02_B-01.txt`, `2026-12-02_B-02.txt`, `2026-12-02_B-03.txt`
- **Result (IaC and boot tests):** PASS for all three in the final run (`tests/check.sh boot`,
  RUN_ID 20261202T095812Z): cloud-init done after 80 s (ops, incl. the 228 MB
  runner download), 56 s (app), 50 s (db), every `assert_host.sh` check passed.
  One failed B-01 run at 09:42Z is kept: `boot_local.sh` was edited while the
  level ran (bash read a half-written script), not a finding in the VM.

## B-04: staging profile in a 1 GB VM

- **Goal:** 11
- **Check:** `boot_local.sh app-staging --memory 1024`, `assert_host.sh
  app-staging`, then `tests/boot/staging_game.sh`: deploy/ and the game image
  (`docker save | ssh deploy@… docker load`) as the deploy user, env file from
  `render_env.py staging app|db` with throwaway passwords, the staging Postgres,
  the migration job, Traefik + game-1 and node-exporter; the game registers in a
  fake lobby on the laptop; one `protocol_smoke.py --game` through the forwarded
  game port 9182.
- **Pass:** after the game, with all services up: `MemAvailable` ≥ 100 MB and no
  OOM kill in `dmesg`; the game finished.
- **Negative control:** none (measurement).
- **Task:** 12
- **Evidence:** `2026-12-02_B-04.txt`
- **Result (IaC and boot tests):** PASS at 10:07Z: game to `GAME_OVER` in 42.9 s (one row
  `FINISHED` in the staging DB), fake lobby listed `Team02 Staging #1`;
  MemTotal 961 MiB, **MemAvailable 409 MiB** with Postgres, Traefik, game-1 and
  node-exporter up after the game (game-1 213 MiB of 300 MiB), swap used 24 MiB,
  no OOM line in `dmesg`. The autoscaler (a host Python timer, deployed later) was
  not running. One failed run at 09:48Z is kept: cloud-init stopped at the ufw
  rule `9182:9182` (a one-port range ufw rejects), so the firewall, Docker and the
  data volume were never set up; fixed (single port written as `9182`, a
  `tofu test` assertion added) and `setup.sh` now enables ufw before adding rules,
  so a failing rule leaves the VM closed, not open.
- **Result (fix round 1, RUN_ID 20261202T103114Z):** B-01, B-02, B-03 PASS with
  the sudo and installer checks and the gzipped user data; B-04 PASS: game to
  `GAME_OVER` in 6.8 s, MemAvailable 409 MiB, no OOM.

## B-05: team users and host keys on a running VM

- **Goal:** 8
- **Check:** `boot_local.sh app`, then `tests/boot/team_users_local.sh app`: the
  laptop scripts run against the VM through their test hooks (forwarded SSH
  port, no bastion), as the cloud-init team user `tester`.
  `infra/scripts/collect_host_keys.sh` with a wrong `--ops-fingerprint`, then with
  the right one (ops and the VM: `ssh-keyscan` from "ops", here the VM itself);
  every later connection is checked strictly against the collected file.
  `infra/scripts/team_users.sh` with a second key `newbie`: `--dry-run`, the real
  run, a second run; then `newbie.pub` removed and the script run; then added
  again.
- **Pass:** the wrong fingerprint is refused and nothing is written; the
  collected lines for ops and the VM equal the VM's
  `/etc/ssh/ssh_host_ed25519_key.pub`; the dry run creates nothing and leaves
  `AllowUsers` unchanged; after the sync `newbie` logs in and `sudo -n` works, its
  groups, shell, locked password, expiry, home/`~/.ssh`/`authorized_keys` owners
  and modes and its sudo rule equal tester's (made by cloud-init), `AllowUsers` =
  `newbie tester deploy`, `visudo -c` passes, a second run changes nothing; after
  the removal `newbie`'s login is refused, `tester` still logs in, `AllowUsers` =
  `tester deploy`, the account is expired, `authorized_keys` is empty, the home
  exists, no sudo rule; after the re-add login and sudo work again, no expiry.
  **Amendment (fix round, before the run):** the dry run lists
  `would: passwd -l newbie`; with tester's own key file replaced by another key the
  script refuses (exit 1, "differs from your current authorized_keys") and
  tester's `authorized_keys` is unchanged; with the `AllowUsers` line removed from
  the drop-in it refuses ("no AllowUsers line"; the line is put back afterwards).
- **Negative control:** before the sync, `newbie`'s login is refused (so the
  login check can fail); the wrong `--ops-fingerprint` is refused.
- **Task:** handover (team keys without VM replacement, host keys in the repo)
- **Evidence:** `2026-12-08_B-05.txt`

## F-10: VM boot without data volume

- **Goal:** 4
- **Check:** `boot_local.sh db --no-data-disk`; 60 s after cloud-init finished:
  `docker.service` inactive (its condition `/srv/data` is a mount point failed),
  `/srv/data` not mounted, no `/srv/data/postgres`, no postgres process, the
  Docker socket does not answer, `team02-data.service` still retrying. Then the
  volume is hot-plugged (QEMU `device_add`, as CloudStack attaches a volume after a
  replaced VM has booted).
- **Pass:** without the volume Docker stays down and nothing of Postgres exists or
  runs.
- **Negative control:** with the volume, the retrying service formats and mounts it
  and starts Docker within 120 s, and `assert_host.sh db` passes.
- **Task:** 12
- **Postgres with the volume:** F-10 shows that nothing of Postgres exists or
  runs without the volume; that Postgres does run once the volume is mounted
  through the same mechanism is shown by B-04 (staging Postgres on the data
  volume, a full game recorded).
- **Amendment (fix round 1), fixed before its run:** a second F-10 case, foreign
  disks: no data volume, but one disk with a swap signature (not ext4) and one
  with 4 MiB of random bytes and no signature. **Pass:** nothing is formatted
  (`prepare-data.sh` refuses: the swap disk has a signature, the random disk's
  first MiB is not zero), Docker stays inactive, `/srv/data` is not mounted, and
  the first 8 MiB of both disks are byte-identical before and after the boot
  (sha256 on the host). The same refusals, plus `blkid -p` exit codes other than
  2, `wipefs` output or failure, a `cmp` read error and a label appearing after
  `udevadm settle`, are unit-tested with stubbed tools
  (`infra/cloud-init/test_prepare_data.sh`, level unit).
- **Evidence:** `2026-12-02_F-10.txt`
- **Result (fix round 1, RUN_ID 20261202T103114Z):** F-10 PASS again (Docker
  started 16 s after the hot-plug); foreign disks PASS: the swap disk was skipped
  (signature), the random disk refused 4 times ("the first MiB of /dev/vdc is not
  zero"), no `mkfs`, Docker inactive, `/srv/data` not mounted, the first 8 MiB of
  both disks unchanged and the swap signature still there.
- **Result (IaC and boot tests):** PASS (2 of 2 runs): without the volume `docker.service`
  inactive (condition failed), `/srv/data` not mounted, no Postgres directory or
  process, the Docker socket refused, `team02-data.service` retrying with
  "no data volume"; negative control: Docker started 16 s after the hot-plug,
  `assert_host.sh db` passed. Found while building it: QEMU's 4 KiB floppy counted
  as a second blank disk and the script refused to choose (fail-closed, but it
  would never have formatted the real volume); removable disks and disks under
  1 GiB are now ignored.

## Delivery pipeline

The pipeline (`.github/workflows/delivery.yml`, `ops.yml`) deploys from the
self-hosted runner on ops with `deploy/scripts/deploy.sh`. Locally it is proven
against the boot VM (D-03 below); on staging and prod by C-02/C-03 (staging and prod in the cloud).

## D-03: every game container on the deployed digest

- **Goal:** containers
- **Check (local, delivery pipeline):** `tests/boot/deploy_local.sh` on a fresh
  `boot_local.sh app-staging` VM (level boot, `boot-d03-deploy-staging`): the real
  cloud-init, deploy user, deploy key (from the ops address) and host-key check; the
  game image comes from a throwaway registry on the laptop (reverse SSH forward of
  the test user), the lobby is the fake lobby, the secrets are throwaways. Two
  deploys, digest A then digest B (A plus a label): `deploy.sh staging <digest>`,
  which ends with `tests/security/host_audit.sh app-staging`; between them
  `rollout.py --dry-run` with and without a connected client; then the negative
  controls and a SIGTERM during a third deploy.
- **Pass:** both deploys exit 0 with the audit passing (listeners, `.env` 0600,
  sshd, ufw, containers non-root with `cap_drop ALL`, no published port outside
  127.0.0.1, every game container including stopped ones on the deployed digest,
  data volume marker); after deploy A the fake lobby lists `Team02 Staging #1` with
  `ws://127.0.0.1:9182` and `tests/check.sh remote staging` passes against the
  forwarded port; after deploy B game-1 is a new container on B; the autoscaler
  timer runs with the deployed configuration; after the SIGTERM neither the pause
  file nor a rendered env file is left.
- **Negative control:** each found by the audit: (N1) an extra listener on
  `0.0.0.0:9999`; (N2) `.env` mode 0644; (N3) game-1 stopped and left on digest B
  while A is the deployed digest (what a deploy without the recreate step would
  leave).
- **On staging (staging in the cloud):** stop one game container, deploy without recreate:
  found.
- **Task:** 13, 17
- **Evidence:** `2026-12-02_D-03.txt`
- **Result (delivery pipeline, local, RUN_ID 20261202T145519Z):** PASS: deploy A in 93 s
  including the audit, fake lobby entry `Team02 Staging #1|ws://127.0.0.1:9182`,
  `tests/check.sh remote staging` (probe, smoke, game, lobby) green, the autoscaler
  pass wrote its metrics with the deployed configuration; `rollout.py --dry-run`
  left game-1 pending with a connected client (2 connections) and picked it without;
  deploy B recreated game-1 on B; negative controls N1 (0.0.0.0:9999), N2 (.env 644)
  and N3 (stopped game-1 on B while A is deployed) each found; SIGTERM: exit 143, no
  pause file, no rendered file. Earlier attempts on the same day (not in the file,
  they ran before the check was wired into level boot) found two deploy bugs, fixed
  before this run: the bundle kept the runner's umask 077 (Postgres could not read
  `db/init`), and the audit's own parser dropped the host facts. They also found that
  Traefik listens on all ten entry points (CHANGELOG).
- **Boot level with this check:** B-01, B-02, B-03, F-10 (both cases), B-04 PASS in
  the same run (cloud-init with `team02-host-facts` and the hardened installer).
- **Amendment (fix round 1), fixed before its run:** after deploy B a deploy of a
  digest the registry does not have. **Pass:** it fails at the pull; `.env` is
  byte-identical (sha256) before and after, `.env.new` is gone, no pause file; a
  stopped game-1 is started again by an autoscaler pass (from the old `.env`, on
  B). The audit's staging listeners are now `*:9182` only outside loopback, the
  unused entry points 9183–9191 on 127.0.0.1 (N1 unchanged).
- **Result (fix round 1):** boot level RUN_ID 20261202T152631Z: B-01…B-04 and both
  F-10 cases PASS, **D-03 FAIL**: the first deploy stopped in the app step (the new
  running-game count aborted under `set -e` when no game ran; the unit test had not
  covered a first deploy). Fixed and covered by `test_host_steps.sh`; rerun
  RUN_ID 20261202T154259Z (`CHECK_FILTER='^boot-d03'`, cloud-init unchanged) PASS:
  deploy A in 82 s, deploy B (Traefik hash unchanged, drain), the unknown digest
  failed at the pull with `.env` byte-identical and `.env.new` gone, the autoscaler
  started the stopped game-1 again on B, N1–N3 found, SIGTERM clean. Only `*:9182`
  listens outside loopback on app-staging.

## C-01: CI green

- **Goal:** 7
- **Check:** the CI run of the pull request `stufe2` → `cloud-project`
  (`.github/workflows/ci.yml`: unit, lint, python-tests, tofu, promtool, compose,
  image) and CodeQL.
- **Pass:** every job green.
- **Negative control:** a failing test blocks the run (shown locally by the
  check.sh self-test; on GitHub with a deliberately failing commit on a branch).
- **Task:** 13 (after the push, which needs the team's agreement)
- **Evidence:** `2026-12-03_C-01.txt` (run URLs)
- **Result 2026-12-03:** PASS on commit 9b2997f. The first run (c4abe96) failed on the
  runner's newer shellcheck (SC2329 on indirectly called test stubs), which also
  showed that a failing check blocks the pull request.
- **Correction 2026-12-09 (from S-22):** the red run showed a failing check, but
  GitHub does not require the checks for a merge today: the ruleset that lists
  "Build & Test" and "Lint" applies to no branch, and the classic protection of
  `cloud-project` requires only one approval. "A failing check blocks the pull
  request" is therefore not proven on GitHub; that part of the negative control
  stays open until the ruleset is fixed and S-22 is repeated.

## I-05: Stage 1 unchanged around every apply

*Closed 2026-12-13: Stage 1 is deleted, `stage1_snapshot.sh` is removed. The results
below stay as the record up to the cutover.*

- **Goal:** 1
- **Check:** `infra/scripts/stage1_snapshot.sh <label>` (read-only list calls) before
  and after each apply: the Stage 1 VM, and the firewall rules and port forwards of
  the Stage 1 IP, normalised and sorted.
- **Pass:** the snapshots before and after an apply are identical.
- **Negative control:** the script refuses to write a snapshot when the Stage 1 VM
  is not found, so an empty listing can't pass as "unchanged".
- **Evidence:** `2026-12-02_I-05-baseline.json`
- **Result 2026-12-02 (baseline):** `team02-game-01` Running on `s2.2c4g`, NIC
  10.1.0.158; firewall 22 and 8082–8091 from 10.98.0.0/16; port forwards 22 and
  8082–8091 to the VM. The first try listed nothing, because Stage 1 lives in the
  team project: the list calls now pass `projectid=-1`.
- **Result 2026-12-12 (apply #1):** PASS. `2026-12-12_I-05-before-p1.json` equals
  the 03.12. snapshot, and `2026-12-12_I-05-after-p1.json` equals `before-p1`
  (diff empty).

## RC-01: the Stage 1 autoscaler can't take Stage 2 lobby entries

- **Goal:** 1
- **Check:** one read-only SSH connection to `team02-game-01`: autoscaler script,
  systemd units, files in `/opt/labyrinth`, authorized keys, OS and memory, egress
  to ghcr.io, the S3 endpoint and ntfy.sh. Quote the lines where the autoscaler
  matches lobby entries.
- **Pass:** it can't match `Team02 Prod #N`, `Team02 Staging #N` or `Team02 Local #N`.
- **Evidence:** `2026-12-02_RC-01.txt`
- **Result 2026-12-02:** PASS. The autoscaler keeps only entries whose URI starts
  with `ws://172.16.20.14:` and ignores names; Stage 2 registers with its own public
  IP. Egress to all three endpoints works; Ubuntu 24.04.5, 3.0 GB memory available.

## I-01: first plan for network, ops and staging

- **Goal:** 8
- **Check:** `tofu plan -var enable_prod=false` against the real state, then
  `plan_guard.sh`; Stage 1 snapshot before the plan.
- **Pass:** only creates (network, ops and app-staging with their data disks,
  firewall and port forwards 22/3000/9182 from 10.98.0.0/16, staging snapshot
  policy), guard exit 0, Stage 1 snapshot identical to the baseline.
- **Evidence:** `2026-12-03_I-01.txt`, `2026-12-03_I-05-before-p1.json`
- **Result 2026-12-03:** PASS (plan only, not applied). 10 to add, 0 to change,
  0 to destroy. The first attempt failed on the buckets' default server-side
  encryption, which the platform's object store can't serve; it was removed.
- **Result 2026-12-12 (re-plan + apply #1):** plan PASS again (10 create, guard OK,
  Stage 1 identical). Apply **failed in part** on two provider 0.7.0 bugs with
  project resources: `cloudstack_port_forward` can't find a project VM (upstream
  #355), `cloudstack_snapshot_policy` creates the policy but can't read it back.
  Both replaced by `terraform_data` + scripts that call `cmk` with the project
  (tested against a stub); two follow-up plans needed `ALLOW_DELETE` for the empty
  `cloudstack_port_forward.s2` only. Final apply exit 0; all ten intended objects
  exist. Evidence `2026-12-12_I-01.txt`.


## Cloud checks, pre-registered (written 09.12.2026, not run yet)

Each entry below fixes goal, check, pass criterion and negative control **before**
its first run, copied from the test catalogue in `../PLAN.md` and made concrete
where the procedure is now known. The commands are in `../RUNBOOK.md` ("Staging
proof") or in the PLAN task named. Replace "Result: open" with the dated result
and add the evidence file; never change the criterion after seeing a result (add
an "Amendment" line before a new run instead, as above).

## S-22: GitHub settings

- **Goal:** 7, 5
- **Check:** read-only `gh api` calls: environments with branch policies, secret
  names per environment, repository secrets and variables, secret scanning, push
  protection, fork PR approval, workflow token permissions, the rules that apply
  to `cloud-project`.
- **Pass:** as DESIGN §8 M4, revised 08.12.: three environments limited to
  `cloud-project`; production **without** required reviewers (team decision, the
  prod gate is the reviewed merged PR plus `live`); all M4 secret names; no
  repository secrets; secret scanning and push protection on; fork approval for
  all outside contributors; token read-only; `cloud-project` needs a PR with one
  approval and the checks "Build & Test" and "Lint", no force push or deletion.
- **Negative control:** – (settings read-back).
- **Task:** 15
- **Evidence:** `2026-12-09_S-22.txt`
- **Result 2026-12-09:** **FAIL in part.** Environments, secret names, no repository
  secrets, secret scanning, push protection, fork approval and token permissions
  as required. But the ruleset `cloud-project` has an empty branch condition and
  applies to no branch; the branch is protected only by the classic protection
  (1 approval, no force push, no deletion). The required checks are therefore
  not enforced, and the owner could bypass the review (`enforce_admins` off).
  Fix with the owner token (HANDOVER "Owner-only GitHub actions"), then repeat.
- **Result 2026-12-12 (re-run, `2026-12-12_S-22.txt`):** PASS. The rules on
  `cloud-project` now apply: no deletion, no force push, 1 approval, required checks
  "Build & Test" and "Lint"; environments deploy from `cloud-project` only; no
  repository secrets.

## C-02: staging deploy through the pipeline

- **Goal:** 7
- **Check:** a push to `cloud-project` (or Actions → Delivery → Run workflow):
  build → image checks → `deploy-staging` (`deploy.sh staging`, ending with
  `host_audit.sh app-staging`) → `verify-staging` (`tests/check.sh remote
  staging`: probe, smoke, `--game`, lobby entry).
- **Pass:** every job green; the lobby lists `Team02 Staging #1` with
  `ws://<s2-ip>:9182`; the run summary names the digest.
- **Negative control:** a deliberately failing check on a scratch branch shows a
  red run (as C-01); a staging deploy that fails (e.g. a digest the registry does
  not have, D-03 local amendment) stops the run before any prod job.
- **Task:** 17 · **Evidence:** `<date>_C-02.txt` (run URL, digest, job list)
- **Result 2026-12-12:** PASS (2 runs, stufe2-verify, R42): build, deploy-staging, verify-staging green; prod skipped (`live` false); `remote staging --public` all passed. First run failed once at the GHCR push (`denied`), not reproduced.

## D-03 (staging): every game container on the deployed digest

- **Goal:** containers
- **Check:** the host audit at the end of `deploy-staging`; plus the staging form of
  the negative control (entry D-03 above).
- **Pass:** audit PASS in the C-02 run.
- **Negative control:** stop game-1 on app-staging, leave it on an older digest,
  run `host_audit.sh app-staging` → found.
- **Task:** 17 · **Evidence:** `2026-12-12_D-03-staging.txt` · **Result 2026-12-12:** PASS (staging): host audit checks every game container's digest; game-1 on the deployed digest.

## S-03: per-IP limit with real source addresses

- **Goal:** 5
- **Check:** laptop A (VPN) opens limit + 1 = 6 connections to `<s2-ip>:9182`
  (`k6 run -e TARGET=<s2-ip> -e PORT=9182 -e OTHER_PORT=none -e CONNECTIONS=6
  -e HOLD=60 loadtest/k6/flood.js`); while they are held, laptop B connects
  (`protocol_smoke.py --url ws://<s2-ip>:9182/game`).
- **Pass:** A gets at most 5 accepted, the 6th refused; B's smoke passes.
- **Negative control:** if B is refused too, both share one counter (source
  addresses masked by NAT): the check has found a fault; fix and repeat.
- **Task:** 17 · **Evidence:** `2026-12-12_S-03.txt` (source IPs redacted) · **Result 2026-12-12:** PASS with deviation. Connections arrive with the laptop's own VPN address (no NAT masking); a second source (ops, internal path) gets 101 while the laptop's 6th gets 429. Deviation: no second laptop through the public forward, no real client.

## S-11 / S-12: flood and malformed input on staging

- **Goal:** 5
- **Check:** `flood.js` (`OTHER_PORT=none`, one game port on staging) and
  `malformed.js` against `<s2-ip>:9182` from one laptop.
- **Pass:** as locally (S-01, S-02): ≤ 5 of 200 accepted; container stays up and
  answers a smoke afterwards.
- **Negative control:** – (the local runs had the limit-off control).
- **Task:** 17 · **Evidence:** `2026-12-12_S-11.txt, 2026-12-12_S-12.txt` · **Result 2026-12-12:** PASS. Flood: 5 accepted, 195 refused (429). Malformed: expected reactions, normal client served afterwards, container up.

## S-13: port scan of the Stage 2 IP from the VPN

- **Goal:** 5
- **Check:** `nmap -Pn -p- <s2-ip>` from a laptop on the VPN.
- **Pass:** open only 22, 3000 and 9182 before prod exists; 22, 3000, 9082–9091,
  9182 after Task 18.
- **Negative control:** – (any extra open port is the finding).
- **Task:** 17, 18 · **Evidence:** `2026-12-12_S-13.txt` · **Result 2026-12-12:** PASS (before prod): only 22, 3000, 9182 open. Re-run after Task 18: open.

## S-14: port scan from inside (ops → each VM)

- **Goal:** 5
- **Check:** on ops (team user), `nmap -Pn -p- 10.1.2.30` (and `.20`, `.21` after
  Task 18); `nmap` is not installed by cloud-init: run it in a container
  (`sudo docker run --rm --network host <pinned nmap image> ...`) or install it
  temporarily and note that in CHANGELOG.
- **Pass:** only the ports of the ufw table in `infra/README.md` for that VM.
- **Negative control:** a temporary listener on app-staging
  (`python3 -m http.server 9999`) plus a temporary `ufw allow from 10.1.2.10 to
  any port 9999 proto tcp` → found open; both removed right after (CHANGELOG).
- **Task:** 17, 18 · **Evidence:** `2026-12-12_S-14.txt` · **Result 2026-12-12:** PASS (app-staging): 22, 8899, 9100, 9182 from ops. app-prod/db-prod after Task 18: open.

## S-15: Trivy on the deployed digest

- **Goal:** 5
- **Check:** `trivy image ghcr.io/cl3mi/labyrinth-server@<digest of C-02>`
  (`tests/lib/tools.sh` provides trivy).
- **Pass:** 0 CRITICAL; HIGH listed.
- **Negative control:** – (the CI gate already fails on CRITICAL).
- **Task:** 17 · **Evidence:** `2026-12-12_S-15.txt` · **Result 2026-12-12:** PASS. 0 CRITICAL; 3 HIGH (glibc in the base image, fix available) noted as open point.

## S-16: database reachable only from app-prod

- **Goal:** 5
- **Check:** TCP to `10.1.2.21:5432` from app-staging and from ops; a
  `labyrinth_app` login from app-prod.
- **Pass:** TCP times out from app-staging and ops; the login from app-prod works.
- **Negative control:** a temporary ufw rule on db-prod allowing ops → the connect
  from ops succeeds; rule removed afterwards (CHANGELOG).
- **Task:** 18 · **Evidence:** `2026-12-12_C-03.txt` (S-16 section) · **Result 2026-12-12:** PASS. 5432 not reachable from app-staging and ops; app-prod connects, Hikari pool started.

## S-18 (cloud): Object Lock on the real backup bucket

- **Goal:** 4
- **Check:** on the first staging backup object: delete by version ID, and by
  version ID with `--bypass-governance-retention`; plain delete.
- **Pass:** both version deletes AccessDenied; the plain delete only adds a delete
  marker, the version is still listed.
- **Negative control:** the local governance bucket run (entry S-18 above).
- **Task:** 17 · **Evidence:** `2026-12-12_S-18-cloud.txt` · **Result 2026-12-12:** PASS. COMPLIANCE until 26.12.; delete by version ID refused with and without the bypass header.

## S-20: firewall and port forwarding rules via the API

- **Goal:** 5, 8
- **Check:** `cmk list firewallrules ipaddressid=<s2-ip id>` and
  `cmk list portforwardingrules ipaddressid=<s2-ip id>`.
- **Pass:** exactly the set in DESIGN §5.3 (22, 3000 → ops; 9182 → app-staging;
  after Task 18 9082–9091 → app-prod), each from `10.98.0.0/16` only.
- **Negative control:** – (any extra rule is the finding).
- **Task:** 16 · **Evidence:** `2026-12-12_S-20.txt` · **Result 2026-12-12 (after
  apply #1):** PASS. Firewall 22, 3000, 9182 from 10.98.0.0/16 only; forwards 22 and
  3000 → team02-ops, 9182 → team02-app-staging. Re-run after Task 18 for 9082–9091.

## S-21: no secrets in history or state

- **Goal:** 5
- **Check:** `gitleaks detect` over the whole history; `tofu state pull | grep -E
  'PASSWORD|SECRET|PRIVATE'`.
- **Pass:** gitleaks clean (allowed findings only as listed in `.gitleaksignore`);
  no grep hit.
- **Negative control:** a planted fake secret on a scratch branch is found.
- **Task:** 20 · **Evidence:** `2026-12-12_S-21.txt` · **Result 2026-12-12:** PASS. History clean; state 0 hits (only field names and base64 null provider data case-insensitively); planted token found.

## I-02: no drift after the apply

- **Goal:** 8
- **Check:** `tofu plan` right after `tofu apply p1` (and after p2).
- **Pass:** "No changes."
- **Negative control:** – (the guard fixtures test the plan reader).
- **Task:** 16, 18 · **Evidence:** `2026-12-12_I-01.txt` (section I-02) · **Result
  2026-12-12 (p1):** PASS, exit 0 with `-detailed-exitcode`, "No changes."; the port
  forward script re-run with the state's input reports "in sync". p2: open.

## I-03: VM replacement drill (app-staging)

- **Goal:** 8, 4
- **Check:** a comment change in `infra/cloud-init/app.yaml.tftpl` → plan shows a
  **replacement** of `app-staging`; apply with
  `ALLOW_DELETE='cloudstack_instance.vm["app-staging"]'`; redeploy through the
  pipeline; data volume attached with its marker; fingerprint before = after.
  Timed. Then a second plan: no disk diff. Stage 1 snapshot diff empty.
- **Pass:** fingerprints equal, Docker started only after the volume was mounted,
  time recorded.
- **Negative control:** F-10 (VM without data volume does not start Docker).
- **Task:** 17 · **Evidence:** `2026-12-12_I-03.txt` · **Result 2026-12-12:** PASS. Replacement (not update), data volume re-attached with marker, pre-drill fingerprints equal, 1 min 32 s to VM with data, 5 min 32 s to staging serving via the pipeline.

## I-04: prod plan only creates

- **Goal:** 8
- **Check:** `tofu plan -var enable_prod=true -out p2` → `plan_guard.sh p2`.
- **Pass:** only creates (db-prod, app-prod, their disk, rules, snapshot policy),
  guard exit 0, Stage 1 snapshot equal.
- **Negative control:** guard fixtures (unit level).
- **Task:** 18 · **Evidence:** `2026-12-12_I-04.txt` · **Result 2026-12-12:** PASS. Creates only for prod (app-prod, db-prod, disk, policy); firewall adds 9082–9091 from the VPN; port-forward set replaced (R47); I-02 and I-05 pass.

## R-02 (staging) / R-03: backup and restore drill on staging

- **Goal:** 4
- **Check:** (R-02) start the backup unit on app-staging, then on a laptop download
  and decrypt the object and restore it into a local Postgres; (R-03) fingerprint
  of staging → drop `player_result` → `tools/restore_from_laptop.sh staging latest
  <key> team02-app-staging` → fingerprint. Timed from the drop to the second
  fingerprint.
- **Pass:** fingerprints of `game` and `player_result` equal; R-03 < 30 min.
- **Negative control:** the corrupted-object run of R-02 local.
- **Task:** 17 (teammate reproduction: Task 19 Step 7) · **Evidence:**
  `<date>_R-02-staging.txt`, `<date>_R-03.txt` · **Result 2026-12-12:** PASS. R-02: dump decrypted on the laptop, `game` and `player_result` data present, `game_snapshot` data absent. R-03: fingerprints equal before and after, drop → verified 15 s.

## R-04: snapshot policies

- **Goal:** 4
- **Check:** `cmk list snapshotpolicies volumeid=<id>` for the db-prod and
  app-staging data volumes.
- **Pass:** a daily policy (03:30 Europe/Vienna, keep 7) on both.
- **Negative control:** –
- **Task:** 18 · **Evidence:** `2026-12-12_I-04.txt` (R-04 section) · **Result 2026-12-12:** PASS. Daily 03:30 Europe/Vienna, keep 7, on team02-app-staging-data and team02-db-prod-data.

## R-05: first nightly prod backup

- **Goal:** 4
- **Check:** the morning after the first prod deploy: object under
  `s3://team02-backups/prod/`; `labyrinth_backup_last_success_timestamp_seconds{env="prod"}`
  in Prometheus.
- **Pass:** object present, `BackupTooOld` and `BackupMissing` silent.
- **Negative control:** the `promtool` cases (an old timestamp fires the alert).
- **Task:** 18 · **Evidence:** `2026-12-13_R-05.txt` · **Result 2026-12-13:** PASS. `prod/2026-12-13T0200Z.dump.age` (13392 bytes, 02:01 UTC), backup timestamp 6.3 h old, `BackupTooOld` and `BackupMissing` silent.

## R-06 (cut list): restore from a volume snapshot

- **Goal:** 4
- **Check / pass:** restore the staging data volume from its snapshot → fingerprints
  equal. Only if time allows.
- **Task:** 17 · **Evidence:** `2026-12-12_R-06.txt` · **Result 2026-12-12:** PASS. Copy restored from a fresh snapshot (side by side, not swapped in) has the live fingerprint; ~45 s snapshot → verified copy; everything removed, tofu plan clean.

## F-03 (staging): idle cold start at cpus 0.5

- **Goal:** 4
- **Check:** on an idle app-staging (no game), stop Postgres
  (`labyrinth-postgres`), restart game-1, measure from the restart until Docker
  reports `healthy` and until the WebSocket probe from a laptop answers 101; start
  Postgres again.
- **Pass:** healthy < 15 s and routable < 12 s. Otherwise the CPU limit goes to 1.0
  (laptop idle start was 13.93 s).
- **Negative control:** – (F-03 local had `SPRING_FLYWAY_ENABLED=true`).
- **Task:** 17 · **Evidence:** `2026-12-12_F-03-staging.txt` · **Result 2026-12-12:** PASS. healthy ≤ 9.68 s, routable 6.66 s at cpus 0.5.

## F-11: kill test on staging

- **Goal:** 4, 9
- **Check:** (a) a crash of the JVM in game-1 (`kill -SEGV 1` inside the container;
  `docker kill` would count as a manual stop and the restart policy would not act)
  → seconds until the WebSocket probe from a laptop answers 101 again, 3 runs;
  (b) the phone alert comes from O-01 (below): a crash that heals in < 12 s is
  shorter than `GameInstanceDown`'s `for: 1m`, so by design it does not page.
- **Pass:** (a) routable < 12 s in each run (median of 3 reported); (b) as O-01.
- **Negative control:** F-01 local (`restart: "no"`).
- **Task:** 17 (teammate reproduction: Task 19 Step 7) · **Evidence:** `2026-12-12_F-11.txt` · **Result 2026-12-12:** PASS. 7.01 / 6.30 / 7.17 s, median 7.01 s (< 12 s). Teammate reproduction: open.

## O-01 (phone, staging): alert on a phone

- **Goal:** 9
- **Check:** stop the autoscaler timer on app-staging (so it does not heal first),
  hang game-1 (`docker kill --signal=STOP`), wait for the ntfy notification on a
  team phone, then `--signal=CONT` and start the timer again.
- **Pass:** `GameInstanceDown staging …` on the phone < 2 min after the hang;
  resolved message after the recovery.
- **Negative control:** O-02 local (a TCP probe would have stayed green).
- **Task:** 17 · **Evidence:** `2026-12-12_O-01.txt` + screenshot · **Result 2026-12-12:** PASS. `GameInstanceDown` after 81 s, webhook sent ≤ 96 s, 0 failed; the push arrives on the phone (confirmed by Clemens in the ntfy app, 12.12.). Screenshot for the deck: open.

## D-01: rollback to the previous digest

- **Goal:** 7
- **Check:** Actions → Delivery → Run workflow on `cloud-project` with `digest` =
  the previous run's digest and `no_drain` ticked. Timed from the dispatch (the
  "approval" for a rollback) until `deploy-staging` is green (and, once prod is
  live, `deploy-prod`).
- **Pass:** < 5 min from dispatch to every instance on the previous digest.
- **Negative control:** – (the audit in the deploy checks every container's digest).
- **Task:** 17 · **Evidence:** `2026-12-12_D-01.txt` · **Result 2026-12-12:** PASS. Run workflow with the previous digest and no_drain: deploy-staging green 42 s after the dispatch, prod rolled back after 2 min 08 s. Verify production red on a defect of the check (always game-1), fixed in PR #96.

## C-03: prod deploy through the pipeline

- **Goal:** 7
- **Check:** the commit with `"live": true` (plus prod IP, `age.pub`, prod host keys)
  merged through a reviewed PR; the push run deploys staging, verifies it, then
  `prod-gate` → `deploy-prod` → `verify-prod`.
- **Pass:** all jobs green; lobby lists `Team02 Prod #1`/`#2` with
  `ws://<s2-ip>:9082/9083`; `host_audit.sh` PASS on app-prod and db-prod.
- **Negative control:** a run with `live` false ends after staging (shown by every
  run before Task 18).
- **Task:** 18 · **Evidence:** `2026-12-12_C-03.txt` · **Result 2026-12-12:** PASS. The lobby lists Team02 Prod #1/#2 at ws://172.16.20.22:9082/9083; host audit of db-prod and app-prod passes; all 29 Prometheus targets up.

## G-01 (prod) / G-02: no names in Loki, no username column

- **Goal:** 6
- **Check:** (G-01) a prod test game with players `Alice` and `Bob`, then a Loki
  search for `Alice|Bob|10\.98\.`; (G-02) `\d player_result` on db-prod.
- **Pass:** 0 Loki hits; no `username` column.
- **Negative control:** (G-01) the same search over `docker logs` of that game
  container → hits.
- **Task:** 18 · **Evidence:** `2026-12-12_C-03.txt` (G-01 prod, G-02 sections) · **Result 2026-12-12:** PASS. G-01 prod: 0 Loki hits (negative control in the file); G-02: no `username` column.

## P-01..P-03: SLO load test on prod

- **Goal:** 2
- **Check:** announced window, `game.js GAMES=10 PLAYERS=4` against prod ports
  9082–9091 from ≥ 2 laptops (5 games each), 3 runs; Grafana screenshots.
- **Pass:** median p95 move response < 200 ms.
- **Negative control:** –
- **Task:** 19 · **Evidence:** `2026-12-12_P-01.txt` · **Result 2026-12-12:** PASS. p95 54 / 48 / 47 ms, median 48 ms (10 games × 4 players, 3 runs). Deviation: one laptop. Grafana screenshots: open.

## P-04: stress test

- **Goal:** 2
- **Check / pass:** raise `ROTATIONS` until p95 > 200 ms or errors > 1 %; report the
  breaking point and the first saturated resource.
- **Task:** 19 · **Evidence:** `2026-12-12_P-04.txt` · **Result 2026-12-12:** no breaking point within the admission limit: p95 41–48 ms, 0 errors for ROTATIONS 1…64 with 8 games × 4 players; app-prod CPU ≤ 73 %, no resource saturated. The cap is admission (10 × 4 players).

## F-21..F-23: reboot of app-prod

- **Goal:** 4
- **Check:** `cmk reboot virtualmachine id=<app-prod>`, 3 runs.
- **Pass:** instances back in the lobby < 60 s each run.
- **Task:** 19 · **Evidence:** `2026-12-12_F-21.txt` · **Result 2026-12-12:** PASS (1 run). Prod back in the lobby 51.4 s after the API reboot (game port 49.3 s); boot_id changed. A first attempt with a mistyped VM id is documented and not counted.

## A-01: player-visible availability

- **Goal:** SRE
- **Check:** at 13.12. 20:00, `avg_over_time(labyrinth:joinable:bool{env="prod"}[<window>])`
  from go-live (noted here when prod goes live) to 13.12. 20:00.
- **Pass:** ≥ 99.5 % over the measured window. **The window is short:** with prod
  live on about 12.12., it is roughly one day, not the 7 days DESIGN §6 targets.
  The report states the measured window and its length; platform outages only
  excluded under the rule in DESIGN §6.
- **Negative control:** stop the staging game container for 5 min → the staging SLI
  drops by the matching share.
- **Task:** 18 (start), 19 · **Evidence:** `<date>_A-01.txt` · **Go-live:** 2026-12-12 15:50:56 UTC · **Negative control 2026-12-12:** PASS (staging 0.75 over 20 min with 302 s down, expected 0.748; `2026-12-12_A-01.txt`) · **Interim 18:34 UTC:** 0.9328 (after P-04 and F-21; 18:06: 0.9614); projection to 13.12. 20:00 ≈ 0.9935 measured, ≈ 0.9964 without the proven P-04 measurement error (autoscaler metrics stale while paused, fixed); the gaps are 45 s at go-live and 3 × 90 s during the P-01 runs (all 10 instances busy, autoscaler paused) · **Interim 2026-12-13 08:32 UTC:** 0.9893 measured over 60102 s since go-live (not final, `2026-12-12_A-01.txt`) · **Result:** open (window until 13.12. 20:00).

## K-01: cost

- **Goal:** 11
- **Check:** the CloudStack quota API (`quotaSummary`, `quotaStatement` since
  go-live) through `cmk`, read-only.
- **Pass:** a cost table per resource, Stage 1 vs Stage 2, with a justification.
- **Task:** 19 · **Evidence:** `2026-12-12_K-01.txt` · **Result 2026-12-12:** PARTIAL. Stage 1 measured 59.06 €/month (November statement); Stage 2 estimated ~150 €/month from those unit prices (no tariff API, usage aggregated with days of delay). Re-measure from the statement for 13.–20.12.

## M-02: RAM per VM in the cloud (measurement)

- **Goal:** 11 (capacity from measurements, replaces the local M-00 for the slides)
- **Check:** Prometheus on ops, read-only: maximum used RAM per VM and per game
  container in the P-01 and P-04 windows of 12.12., and idle.
- **Pass:** – (a measurement, no criterion); it must name its windows and queries.
- **Evidence:** `2026-12-12_M-02.txt` · **Result 2026-12-12:** app-prod at most 2.1 of 3.8 GiB under load and stress; 10 game containers 1.4 GiB together, one at most 146 MiB (M-00 local: 158.8); db-prod and app-staging ≤ 0.5 of 0.9 GiB, ops 0.9 of 1.9 GiB. No VM is RAM-bound.

## PK-01: Stage 1 parked (cutover, DESIGN D2)

- **Goal:** 11, anti-goal Stage 1
- **Check:** baseline `I-05-before-park`; stop `team02-game-01`; snapshot of its
  root volume; template from the snapshot; destroy with expunge; project counts.
- **Pass:** snapshot `BackedUp` and template ready **before** the destroy; RAM in
  use drops by 4096 MB; network, IP and firewall rules of Stage 1 unchanged.
- **Evidence:** `2026-12-12_PK-01.txt` · **Result:** see the evidence file.
- **Follow-up 2026-12-13:** the team decided not to restore Stage 1; template,
  snapshots, network, IP and keypair deleted (same file). No restore path remains.

## GD-01 / PM-01: game day and postmortem

- **Goal:** SRE
- **Check:** one announced hour; the team attacks prod with its own IPs and public
  source (flood, malformed input, reconnect storms; never fake lobby entries in
  the shared lobby); blameless `POSTMORTEM.md` for the most significant finding.
- **Pass:** the document exists with timeline, SLI impact, causes and tracked
  actions.
- **Task:** 19 · **Evidence:** `<date>_GD-01.txt`, `../POSTMORTEM.md` · **Result 2026-12-12:** PM-01 done (`../POSTMORTEM.md`: cAdvisor without container series in the cloud; timeline, impact, causes, 6 actions, 4 done). GD-01 (the team's attack hour on prod): open.

## D-02: a teammate follows the RUNBOOK

- **Goal:** 10
- **Check:** a teammate who did not write it follows `RUNBOOK.md` "Replace a VM"
  and "Rotate the DB app password" on staging using only the doc.
- **Pass:** both work; every place where the doc was wrong is fixed in the doc.
- **Task:** 20 · **Evidence:** `<date>_D-02.txt` · **Result:** open.
