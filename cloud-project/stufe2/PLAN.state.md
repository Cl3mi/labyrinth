# State: Stufe 2 Implementation Plan

Plan: `cloud-project/stufe2/PLAN.md` (spec: `DESIGN.md`, same folder; committed on `stufe2` since 03.12. for the team review)
Milestone: "Manual setup done" reached except the open settings; Task 16 Step 1 done (task 16 of 23)

## Completed task IDs
- 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13 (executed in order 0–9, 11, 10, 12, 13), 14; 15 partly; 16 Step 1

## What's done
- All of Phase 0 is on local branch `stufe2`, from `a3c9c19` to `c4abe96`: 34 commits,
  pushed with PR #76 on 02.12. Every task was reviewed until clean. The whole-branch final review
  found nothing critical; its fix round `b3f595a..c4abe96` was re-reviewed and
  approved. Two parked minors are now PLAN Task 16 Step 4b (BackupMissing gate, typo).
- Test levels: unit, image, stack, full and boot pass; faults passed (about 50 min,
  budget 60 min).
- Team doc "Labyrinth Stage 2: implementation notes":
  https://claude.ai/artifact/6p9gjhzUCR2JUyfWJXdJ8v. Tasks 0–13 are Done and each has
  a row in "What was implemented"; it is at rev 22.
- Ledger with every ruling (R1–R36), deferred minor and fact for later tasks:
  `.superpowers/sdd/PLAN/progress.md` (local working copy; snapshot in
  `cloud-project/stufe2/implementation/progress.md`). Trust it and `git log` over memory.

## What's next
- Status 03.12.: PR #76 (stufe2 → cloud-project) is open with CI green and holds
  the planning docs for the team review. Task 14 is done: RC-01 PASS, the Stage 1
  baseline is taken, and the first team key is committed. Task 15 is done except
  the open settings listed below. Task 16 Step 1 is done: plan p1 has 10 creates,
  the guard passes, and nothing is applied.
- **Before the first apply (Task 16 Step 2):**
  - team review and merge of PR #76;
  - teammates' SSH public keys in `infra/team-keys/` (adding one later replaces
    every VM);
  - re-plan, then the user's OK on the plan.
- **GitHub settings (M4):** deployment branch `cloud-project` on the three
  environments, secret scanning with push protection and fork approval for all
  external contributors are set (03.12., via `gh api`). Required reviewers on
  production are deliberately not set (user decision).
- **Other open items:**
  - team age key pair, then commit `deploy/db/backup/age.pub` (before prod);
  - real-client checks and the phone ntfy test (staging);
  - GHCR visibility after the first build;
  - the lecturer mail is skipped (user decision): no RAM increase and no
    team02.app.dibse.at DNS.
- **Checks added to later tasks:**
  - Task 16 Step 3: user data starts with `1f 8b`, cloud-init done, second plan
    clean, disk `delete_protection` decision;
  - Task 16 Step 4b: BackupMissing gate and a typo fix;
  - Task 17 Step 4: idle cold start at cpus 0.5;
  - Task 18: set prod `live` to true.
  - The first staging deploy needs `--no-drain` or no running game.

## Decisions / deviations since the plan was written
- Until 03.12. the planning docs and this state file were local only; since then
  they are committed for the team review (user decision).
- Execution was subagent-driven. Branch model: Tasks 0–13 on `stufe2` with one PR
  into `cloud-project`; Tasks 14–22 from `cloud-project`.
- The Task 1 confirmation gate moved to before the merge (R8). Manual steps are
  collected for one session (R6).
- Values changed during execution (already applied in PLAN/DESIGN):
  - Hikari `CONNECTIONTIMEOUT=3000`;
  - `UNHEALTHY_BEFORE_RESTART=30`, paused counts as unhealthy;
  - Alertmanager critical alerts have `group_wait 5s`;
  - LogsDropped also counts Alloy rate-limit drops, and Alloy is scraped on every
    VM;
  - faults budget is 60 min;
  - cpus 0.5 confirmed under load, with a final check on staging.
- Infrastructure added beyond the plan text:
  - `deploy` has sudo for exactly two root helpers: `team02-install-units` and the
    read-only `team02-host-facts`;
  - user data is shipped as base64gzip;
  - an env `live` flag gates prod monitoring targets;
  - a `DELIVERY_ENABLED` repo variable gates the self-hosted jobs.
- Accepted residual risks:
  - a newline in a player name can't be masked;
  - masking depends on Spring Boot's default log pattern;
  - no per-connection message rate limit;
  - the Spring Boot 4 migration is open (2 CVEs accepted until 31.01.2027);
  - DISCONNECT-then-close double AI conversion (game code frozen);
  - BackupMissing for prod warns until prod exists.
