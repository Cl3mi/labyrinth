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

## ST-00: container start time

- **Goal:** 2
- **Check:** container start → healthy → routable. Measured in Task 4 without a
  proxy: seconds from `docker run` until the Docker health status is `healthy`, and
  until `protocol_smoke.py` (lobby scenario) has passed against the container
  (`tests/gates/start_time.sh <cpus>`). Task 6 repeats it through Traefik.
- **Pass:** median < 12 s (3 runs) at the planned CPU limit.
- **Negative control:** a run at `cpus 0.25` shows that the check fails (median ≥ 12 s
  or not healthy).
- **Also decided from these runs:**
  - CPU limit: the lowest of 1.0 / 0.5 that passes.
  - CDS archive: kept only if it improves the median by ≥ 30 %.
  - C1-only JIT (`-XX:TieredStopAtLevel=1`): kept only if the start time improves
    and neither an AI turn nor P-00 p95 gets more than 20 % slower. The P-00 part
    waits for the load test (Task 11).
- **Task:** 4, 6
- **Evidence:** `2026-11-29_ST-00.txt`
- **Result 2026-11-29 (Task 4):** PASS, median 5.44 s at cpus 0.5 with CDS + C1,
  **provisional**: measured on an idle host only; F-01 and P-00 under load confirm
  0.5 or the limit goes back to 1.0. Synthetic load (4 busy cores): 5.61 s;
  negative control 0.25 → 13.85 s (detected). Earlier session under host load:
  several FAIL runs, kept in the file.
- **P-00 part (Task 11):** C1 stays: median p95 3 ms with and without, mean 11 % and
  throughput 7 % worse with C1, under 20 % (`2026-11-29_P-00.txt`).
- **Task 6 addition (through Traefik):** `docker kill` of game container 1 in the
  local stack (restart policy `unless-stopped`, 0.5 CPU); seconds from the kill
  until `protocol_smoke.py` (lobby scenario) passes again through Traefik's
  `game1` entry point. Same pass criterion (< 12 s, median of 3).
- **Result 2026-11-29 (Task 6):** PASS, median 9.70 s (9.70 / 10.28 / 9.48) through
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
- **Result 2026-11-29 (Task 4):** PASS, peak 158.8 MiB → 2188 MiB ≤ 3600;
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
- **Result 2026-11-29 (Task 6):** PASS with both values: default `readTimeout` (60 s)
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
- **Result 2026-11-29 (Task 6):** **per router.** With `game1` full (5, the 6th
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
- **Result 2026-11-29 (Task 7):** PASS. Run 1: 1 aborted with a stale snapshot, 1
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
- **Result 2026-11-29 (Task 7):** PASS. TOC: `TABLE public game_snapshot`, no
  `TABLE DATA` for it; 0 snapshot rows after the restore; the server logged
  `Marking orphaned game <id> as aborted`, status `ABORTED`. Negative control
  detected (the unfiltered dump has the `TABLE DATA` entry).

## R-02: backup → download → decrypt → restore (local form)

- **Goal:** 4
- **Check:** local form in Task 7 (`tests/backup/test_backup.sh`): local Postgres
  with the production roles, local RustFS as S3 with Object Lock COMPLIANCE 14 d,
  a throwaway age key pair. Rows → `backup.sh local` → fingerprint
  (`tools/db_fingerprint.sql`) → drop table `player_result` →
  `tools/restore_from_laptop.sh local latest <key> <host>` with the SSH hop replaced
  by a local pipe → fingerprint. Also: backup of an empty DB; a corrupted object.
  Task 17 repeats it against the real bucket.
- **Pass:** fingerprints of `game` and `player_result` (count + md5 over all rows)
  equal before and after; an empty DB makes `backup.sh` exit ≠ 0 and leaves the
  metric file unchanged; no DB password in any output.
- **Negative control:** a corrupted object (one byte flipped) → `age` refuses,
  the restore is never invoked, the DB is unchanged (fingerprint equal).
- **Task:** 7 (local), 17
- **Evidence:** `2026-11-29_R-02-local.txt`
- **Result 2026-11-29 (Task 7, local form):** PASS. `game` and `player_result`
  fingerprints equal after drop + restore; corrupted object refused by age, restore
  not invoked, DB unchanged (negative control detected); empty DB: exit 1 at the
  cleanup step, metric file unchanged, nothing uploaded; 0 secret hits.

## S-18: Object Lock on the backup bucket

- **Goal:** 4
- **Check:** local form in Task 7 (`tests/backup/test_backup.sh`) against RustFS
  with a bucket configured like `team02-backups` (Object Lock, default retention
  COMPLIANCE 14 d): on an uploaded backup object, delete by version ID; delete by
  version ID with `--bypass-governance-retention`; plain delete; `prune.sh` with
  the age limit set to 0 days. Task 17 repeats it on the real bucket.
- **Pass:** both version deletes → AccessDenied; the plain delete only creates a
  delete marker and the version is still listed; `prune.sh` logs the refusals and
  exits 0, the versions stay.
- **Negative control:** a governance-mode bucket: the delete with
  `--bypass-governance-retention` succeeds (so the check can tell the modes apart).
- **Task:** 7, 17
- **Evidence:** `2026-11-29_S-18.txt`
- **Result 2026-11-29 (Task 7, local form):** PASS. RustFS 1.0.7: AccessDenied for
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
- **Result 2026-11-29 (Task 11):** PASS. With C1 (production flags): p95 3 / 3 / 3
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
- **Result 2026-11-29 (Task 11):** PASS. 5 accepted, 195 refused with 429; the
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
- **Result 2026-11-29 (Task 11):** PASS. Invalid JSON, unknown type, missing type,
  invalid JSON before CONNECT: `ACTION_ERROR` (GENERAL), connection stays open.
  1 MB frame: close 1009. Containers unchanged (ID, start time, 0 restarts,
  healthy) and a normal client served. Residual risks in the evidence file: every
  rejected message logs an ERROR stack trace (about 15 KB), no per-connection message
  rate limit.
