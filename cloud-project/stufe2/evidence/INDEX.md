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
