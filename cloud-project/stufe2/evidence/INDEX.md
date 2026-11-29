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
