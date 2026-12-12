# Task 1 report: stop storing player names

Status: DONE. Commit: see `git log -1` on stufe2 ("Server: stop storing player names (data minimisation)").

Implemented: V3__drop_player_username.sql (`ALTER TABLE player_result DROP COLUMN username`), removed `username` from `GameRecords.PlayerResult`, the INSERT in `JdbcGameRecorder`, and the call in `GameService`. `GameSnapshot.PlayerState.username` unchanged. No other reader of player_result.username exists.

Tests: `AbstractGameRecorderTest` now asserts via information_schema that the column is absent (placement/score kept); new `MigrationUpgradeTest` (Postgres Testcontainer, Flyway target 2 -> insert game + named player -> migrate latest -> column gone, row count and score unchanged).

TDD:
- RED 1 (tests only): `mvn25 -q test -Dtest='H2GameRecorderTest,PostgresGameRecorderTest,MigrationUpgradeTest'` -> compile error, PlayerResult constructor takes 10 args (expected: record still has username).
- RED 2 (record/INSERT changed, no migration): 5 failures, e.g. `MigrationUpgradeTest:51 expected: <false> but was: <true>`, `finishedGameIsStoredWithRanking:77 expected FINISHED but was IN_GAME` (INSERT fails against NOT NULL username column; expected).
- GREEN: same command, Tests run: 35, Failures: 0, BUILD SUCCESS.
- `tests/check.sh unit`: PASS maven-contracts, maven-management-client, maven-server, shellcheck; ALL PASSED (20261129T002912Z). (Run before a trivial import tidy in MigrationUpgradeTest; that test re-run green.)

Self-review: diff minimal; no planning-doc references; migration comment states its own reason.
Concerns: none.
Manual steps left: Step 0 gate (brackettz confirmation that nothing needs stored names) before merging stufe2; if refused, revert this commit and drop `assert_no_username_column` from Tasks 4 and 7.
