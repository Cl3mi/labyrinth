# State: Stufe 2 Implementation Plan

Plan: `/home/clemi/labyrinth/cloud-project/stufe2/PLAN.md` (spec: `DESIGN.md`, same folder; both local only)
Milestone: "Phase 0 complete" (task 13 of 23, Tasks 0–22)

## Completed task IDs
- 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13 (executed in order 0–9, 11, 10, 12, 13)

## What's done
- All of Phase 0 is on local branch `stufe2`, from `a3c9c19` to `c4abe96`: 34 commits,
  never pushed. Every task was reviewed until clean. The whole-branch final review
  found nothing critical; its fix round `b3f595a..c4abe96` was re-reviewed and
  approved. Two parked minors are now PLAN Task 16 Step 4b (BackupMissing gate, typo).
- Test levels: unit, image, stack, full and boot pass; faults passed (about 50 min,
  budget 60 min).
- Team doc "Labyrinth Stage 2: implementation notes":
  https://claude.ai/artifact/6p9gjhzUCR2JUyfWJXdJ8v. Tasks 0–13 are Done and each has
  a row in "What was implemented"; it is at rev 22.
- Ledger with every ruling (R1–R35), deferred minor and fact for later tasks:
  `/home/clemi/labyrinth/.superpowers/sdd/PLAN/progress.md`. Trust it and `git log`
  over memory.

## What's next
- **User decisions:**
  - push `stufe2` and open the PR into `cloud-project` (R5);
  - GHCR package public, or a pull token for the VMs;
  - check that CodeQL "default setup" is off in the repo settings (M7) before the PR.
- **Merge gates:** brackettz's OK on dropping player names (Task 1 Step 0); CI green
  on the PR (C-01 evidence).
- **Manual items:**
  - team age key pair, then commit `deploy/db/backup/age.pub` (prod deploy refuses
    without it);
  - real-client checks: Task 6 LAN, plus E2E-01, F-01 and F-12;
  - phone ntfy test (O-01, staging; use a hung container);
  - GitHub environments, secrets and variables (list in task-13-report.md), runner
    registration, `public_ip` (Task 15/16).
- **After the merge:** Tasks 14–22 run from `cloud-project` (Phase 1 first cloud
  contact: Task 14 recon, Task 15 manual setup, Task 16 first apply).
- **Checks added to later tasks:**
  - Task 16 Step 3: user data starts with `1f 8b`, cloud-init done, second plan
    clean, disk `delete_protection` decision;
  - Task 17 Step 4: idle cold start at cpus 0.5;
  - Task 18: set prod `live` to true.
  - The first staging deploy needs `--no-drain` or no running game, because the
    Traefik config changed.

## Decisions / deviations since the plan was written
- This state file is local only and never committed (deviation from the
  milestone-checkpoints default).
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
