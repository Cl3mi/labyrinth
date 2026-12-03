# Task 0: Build loop and green baseline

Status: DONE. Commit 6327ff2 "Build loop: tests/check.sh and debug collector" (branch stufe2).

## Implemented
- tests/check.sh: levels chain unit -> image -> stack -> full -> faults (missing level files skipped); `--only`; no argument = highest existing chained level; `boot` and `remote <env>` only when named (REMOTE_ENV exported). Exit 1 on any FAIL, runs tests/debug/collect.sh and prints the folder.
- tests/lib/common.sh: RUN_ID (UTC), OUT_DIR, `check`, `expect_eq`; check.log in tests/out/<RUN_ID>/. On FAIL the last 20 output lines are printed indented.
- tests/lib/tools.sh: `mvn25` (native if JDK 25, else the pinned maven image with the brief's flags, runs in current directory, container name s2t-mvn-PID) and `shellcheck` (local binary else koalaman/shellcheck:v0.10.0@sha256:2097951f02e735b613f4a34de20c40f937a6c8f18ecb170612c88c34517221fb, resolved via docker pull + inspect).
- tests/levels/unit.sh: Contracts install, ManagementClient install, Server test with MANAGEMENT_API_URL=http://127.0.0.1:9, one `python3 -m unittest discover -s <dir>` check per directory containing test_*.py (auto-discovered, none today), shellcheck over tests/**/*.sh.
- tests/debug/collect.sh: docker ps -a, plus state JSON and last 300 log lines for s2t-* containers only (no Config.Env). Lobby/DB/Traefik/Prometheus parts left for Tasks 4, 6, 7, 9.

## Evidence
- Baseline `tests/check.sh unit`: PASS all, 23 s wall (maven-server 16 s, 568 testcases, 0 failures/skips incl. Testcontainers PostgresGameRecorderTest; deps already cached).
```
PASS maven-contracts 3s / PASS maven-management-client 4s / PASS maven-server 16s / PASS shellcheck 0s
ALL PASSED (20261129T002154Z)
```
- Negative control (scratch ScratchFailTest assertEquals(1,2), removed afterwards, not committed): exit 1,
```
FAIL maven-server 18s  ... [ERROR]   ScratchFailTest.fails:4 expected: <1> but was: <2> ... [Tests run: 569, Failures: 1]
FAILED: 1 check(s); logs and debug data in tests/out/20261129T002242Z
```
  tests/out/20261129T002242Z/collect/docker-ps.txt exists.
- Extra controls: a scratch tests/zz/test_x.py was picked up (`PASS python-tests/zz`); a scratch .sh with unquoted `$1` made shellcheck FAIL. Both removed.
- Final `tests/check.sh unit` after removing scratch files: ALL PASSED, 23 s. `git check-ignore` confirms tests/out/ ignored.

## Self-review
- Complete against the brief; plain bash, shellcheck clean (checked by the unit level itself).
- Co-Authored-By line uses "Claude Opus 5.5" as given in the constraints (the harness reminder suggests another name; I followed the constraints file).

## Concerns
- The unit check output on failure is long for Maven (tail 20 lines is mostly Spring stack trace noise); full log is in check.log.
- Baseline wall time excludes first-time dependency download / image pull.

## Manual steps left
None.

## Fix round 1
Commit: see git log ("Build loop: fix errexit in checks, one line per check, collector prefixes").
1. common.sh: `check` now runs `set +e; (set -euo pipefail; fn); rc=$?; set -e`, comment explains why. Negative control (not committed): check function `false; true` prints `FAIL false-then-true 0s`.
2. `check` prints only the PASS|FAIL line; check.sh prints `FAILED: N check(s)`, the check.log path and the collect folder once at the end.
3. collect.sh: `COLLECT_PREFIXES=(s2t-)` documented extension point at the top; only matching containers are collected (verified with a throwaway s2t-ctl container: state + log written).
Evidence: `tests/check.sh unit` ALL PASSED; scratch failing Maven test: exit 1, one FAIL line, log and collect paths printed. Scratch files removed.
Manual steps left: none.
