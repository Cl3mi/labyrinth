# Task 11 report: load and abuse tests

Status: DONE (commit b0284e6 on stufe2, `tests/check.sh full` PASS).

## Implemented
- `loadtest/k6/game.js`: one VU = one player `k6-<game>-<i>`; CONNECT, admin START_GAME (7x7, bonus 0, gameDurationInSeconds=DURATION) once the lobby has PLAYERS; turn = ROTATE_TILE x ROTATIONS, PUSH_TILE {1, DOWN}, MOVE_PAWN to own position. `move_response_ms` = command to next GAME_STATE_UPDATE. ACTION_ERROR -> `turn_errors` + `error_rate`, turn left to the 120 s timer. Thresholds: move p95<200, ws_connecting p95<1000, error_rate<1 %, plus `turns_played count>0` (a script that plays nothing cannot pass). Env: TARGET PORTS GAMES PLAYERS DURATION ROTATIONS SCHEME WS_PATH START_GAP_MS. Summary via `--summary-export`.
- `loadtest/k6/flood.js`: 200 connections to one port held 10 s, normal client on another port at +3 s; thresholds accepted in [1, LIMIT=5], normal client served. `OTHER_PORT=none` skips the normal client (single-port staging).
- `loadtest/k6/malformed.js`: invalid JSON, unknown type, missing type, 1 MB frame, invalid JSON before CONNECT; prints one reaction line per case; fails only if a normal client is not served afterwards.
- `tests/lib/tools.sh`: `k6()` (native if >= 1.0, else `grafana/k6:1.4.2@sha256:3656673d...` with `--network host`, repo mounted rw).
- `tests/levels/full.sh`: `full-load-k6` (GAMES=1, DURATION=60, summary in the run folder), before the alert check.
- `loadtest/README.md`: local runs, all variables, staging/prod, 2-laptop P-01 setup, P-04.
- Evidence: INDEX entries P-00, S-01, S-02 written before the runs; `2026-11-29_{P-00,S-01,S-02}.txt`; two CHANGELOG lines; ST-00 INDEX note.

## Results
- P-00 (GAMES=2, 60 s, cpus 0.5): C1 p95 3/3/3 ms (fresh stack; warm 3/3/3), median 3 ms; no C1 p95 5/3/2, median 3 ms. 0 errors in about 62 000 turns, ws_connecting p95 <= 37 ms. In `full`: p95 6 ms, 0 errors.
- C1 decision: KEEP. Median p95 3 vs 3 ms (0 % slower); mean 1.48 vs 1.33 ms (+11 %); throughput 351 vs 376 turns/s (-7 %); all under 20 %. No C2 memory gate needed (flags unchanged); no-C1 container reached 248 of 300 MiB.
- S-01: 5 accepted, 195 refused (all 429), normal client on 9083 served, containers healthy. Negative control (direct to game-1, no Traefik): 106 accepted.
- S-02: invalid JSON / unknown type / missing type / early invalid JSON: ACTION_ERROR (GENERAL), connection stays open; 1 MB: close 1009. Container ID, start time, restarts 0, health unchanged; normal client served.
- `tests/check.sh full`: ALL PASSED, 46 checks, 7 m 28 s (budget 10 min); full-load-k6 61 s.

## Concerns / residual risks
- Each rejected message logs an ERROR with a stack trace (about 15 KB each, ERROR also at WARN level): log amplification, bounded by json-file rotation, Alloy's 256 KB/s per-stream limit and Loki limits. No per-connection message rate limit.
- Closed-loop load is ~350 turns/s per two games, far above human play; it measures the ceiling, not realistic latency. p95 resolution is 1 ms (Date.now), so the 20 % rule is judged on mean and throughput too.
- k6 runs on the same laptop as the stack (shared CPU) and other projects' containers were running.
- `--summary-export` must point inside the repo when k6 runs in the container (the nine P-00 runs lost their JSON for that reason; numbers come from the end-of-test output). README says so.
- Experimental `k6/experimental/websockets` module (the stable `k6/websockets` is not in 1.4.2).
- Staging flood has no "other port" (single router): README uses `OTHER_PORT=none`.

## Manual steps left
- P-01..P-03 from 2 laptops on prod, P-04 stress (Task 19); S-11/S-12 on staging (Task 17).

## Fix round
Commit separate from b0284e6. (1) P-00 evidence and INDEX state that the C1 decision rests on mean and throughput, not p95 (1 ms resolution). (2) Native-k6 fallback kept; `k6()` in tools.sh prints the version (or image + digest) to stderr at the start of every `run`; README says to copy it; k6 image digest recorded in P-00, S-01, S-02. (3) game.js: a stray ACTION_ERROR now also calls `errorRate.add(true)`. (4) S-01 negative-control command uses `$K6_IMAGE`. Checks: JS syntax, shellcheck, `tests/check.sh unit` ALL PASSED; full.sh unchanged, no full run. The game.js script was not re-run against a live stack in this round (none up); the change is one added line.
