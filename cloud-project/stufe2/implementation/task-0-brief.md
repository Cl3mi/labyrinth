### Task 0: Build loop and green baseline

**Files:** Create `tests/check.sh`, `tests/lib/common.sh`, `tests/lib/tools.sh`, `tests/levels/unit.sh`, `tests/debug/collect.sh`

**Interfaces:**
- **`tests/check.sh [unit|image|stack|full|faults|boot|remote <env>] [--only]`:**
  levels, output and failure handling as in Test & Evidence Strategy → Build loop.
  Exit 0 only if every check passed. Sources `tests/levels/<level>.sh` for each
  level that exists.
- **`tests/lib/common.sh`:** `RUN_ID`, `OUT_DIR`; `check <name> <function>` runs one
  check, times it, prints the `PASS|FAIL` line and appends the output to
  `check.log`; `expect_eq <what> <expected> <actual>` fails with both values.
- **`tests/lib/tools.sh`:** one shell function per tool from Process → Local tools
  (`tofu`, `k6`, `hadolint`, …). Each uses the local binary if `command -v` finds
  it, otherwise `docker run --rm` of the image pinned in that file by tag + digest.
  The first version has `mvn25` and `shellcheck` (for the test scripts themselves);
  later tasks add their tools.
- **`mvn25 <args…>`:** native `mvn` if `java -version` reports 25, otherwise
  `maven:3.9-eclipse-temurin-25@sha256:93b8a14ea2f412782e4e842651273b4d903e35cc496284f178fbbe2d67d00976`
  (tested 29.11.: 568 tests green in 57 s) with:
  - `--network host` and the Docker socket mounted, so Testcontainers works;
  - `--user $(id -u):$(id -g)` and `--group-add <socket gid>`, so `target/` stays
    owned by the user;
  - `~/.m2` mounted as the local repository;
  - the repo mounted at its own path and used as the working directory;
  - `MANAGEMENT_API_URL` passed through.
- **`tests/levels/unit.sh`:**
  - `mvn25 -B -q -DskipTests install` in `Labyrinth.Contracts`, then in
    `Labyrinth.ManagementClient` (the order CI uses);
  - `MANAGEMENT_API_URL=http://127.0.0.1:9 mvn25 -B -q test` in
    `Labyrinth.Server`. The variable keeps `ApplicationTests` out of the shared
    lobby until Task 2's test config does that permanently;
  - `python3 -m unittest discover -s <dir>` for each directory with `test_*.py`.
- **`tests/debug/collect.sh <dir>`:** as in Build loop; Tasks 4, 6, 7 and 9 extend it.

- [ ] **Step 1: Baseline.** `tests/check.sh unit` on the untouched code → PASS. Record the time. If anything is red, stop and report; no task starts on a red baseline.
- [ ] **Step 2: Negative control.** Add a failing assertion to a scratch test (not committed) → `check.sh` exits 1, prints `FAIL`, and the collect folder exists. Remove it → PASS again.
- [ ] **Step 3: Commit** `"Build loop: tests/check.sh and debug collector"`

