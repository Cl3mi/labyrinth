### Task 1: Stop storing player names (D12)

**Files:**
- Create: `Labyrinth.Server/src/main/resources/db/migration/V3__drop_player_username.sql`, `Labyrinth.Server/src/test/java/labyrinth/server/persistence/MigrationUpgradeTest.java`
- Modify:
  - `Labyrinth.Server/src/main/java/labyrinth/server/persistence/GameRecords.java`
    (remove `username` from `PlayerResult`)
  - `JdbcGameRecorder.java:93-101` (INSERT without `username`)
  - the only production constructor call, `GameService.java:448`
- Test: `Labyrinth.Server/src/test/java/labyrinth/server/persistence/AbstractGameRecorderTest.java`:
  - the `PlayerResult` constructor calls at l. 65–66, 120, 225;
  - the `SELECT username, …` at l. 78 and the assertion at l. 82.

  `GameServiceRecordingTest.java:290` compares the *snapshot* player state, which
  keeps its username, so it stays.

**Interfaces:** Produces schema V3: `player_result` without `username`.
`GameSnapshot.PlayerState.username` stays (needed for restore).

- [ ] **Step 0: Gate before the PR merge (moved 29.11.).** brackettz (author of `af6551b`, which added the column on 15.11.) confirms that nothing planned needs stored names; the question is in the team doc. Task 1 is built on `stufe2` meanwhile, since nothing leaves the branch before the merge. If something does need names (e.g. a leaderboard), revert this commit and drop `assert_no_username_column` from Tasks 4 and 7 before merging: stored names first need a purpose, consent and a retention period.
- [ ] **Step 1: Tests**
  - `AbstractGameRecorderTest`: replace the username assertion with
    `assertFalse(columnsOf("player_result").contains("username"))` (via
    `information_schema.columns`); keep the placement and score assertions.
  - `MigrationUpgradeTest` (Postgres Testcontainer): Flyway `target=2`, insert a
    finished game with a username, then migrate to the latest version → the
    migration succeeds, the row is still there, the column is gone, and
    `SELECT count(*) FROM player_result` is unchanged.
- [ ] **Step 2: Run** `cd Labyrinth.Server && ./mvnw -q test -Dtest='H2GameRecorderTest,PostgresGameRecorderTest,MigrationUpgradeTest'` → FAIL.
- [ ] **Step 3: Implement** `ALTER TABLE player_result DROP COLUMN username;`, remove the field from the record and the INSERT.
- [ ] **Step 4: Run** `tests/check.sh unit` → PASS (Docker running).
- [ ] **Step 5: Commit** `"Server: stop storing player names (data minimisation)"`

