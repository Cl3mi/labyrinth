# State: Stufe 2 Implementation Plan

Plan: `cloud-project/stufe2/PLAN.md` (spec: `DESIGN.md`, same folder). Handover
guide for the team: `HANDOVER.md` (read that first).
Position (08.12.): Tasks 0–14 done, Task 15 done except the backup key pair, Task 16
Step 1 (plan) done but stale; next is Task 16 Step 2 (first apply).

## Completed task IDs
- 0–13 (executed in order 0–9, 11, 10, 12, 13), 14
- 15 except M3 (backup key pair); the lecturer mail (M6) is skipped
- 16: Step 1 (plan p1 reviewed on 03.12.) and Step 4b (BackupMissing gate)

## What's done
- Phase 0 (Tasks 0–13): built and tested locally, every task reviewed until clean,
  whole-branch final review clean. Test levels unit, image, stack, full, faults and
  boot pass; CI is green on PR #76.
- Task 14: RC-01 PASS (the Stage 1 autoscaler matches lobby entries only by
  `ws://172.16.20.14:`); Stage 1 baseline snapshot taken.
- Task 15:
  - the S3 buckets exist (bucket default encryption removed, because the object
    store has no key for it);
  - the GitHub environments and secrets are set; the repo variable
    `DELIVERY_ENABLED=true` is set; deployment branches, secret scanning, push
    protection and fork approval are set;
  - production has no required reviewers (user decision).
- Handover preparation (08.12.):
  - team keys no longer rebuild VMs; `infra/scripts/team_users.sh` syncs users on
    running VMs;
  - VM host keys go into `infra/known_hosts`; `collect_host_keys.sh` checks the ops
    fingerprint against the console login screen;
  - the deploy pulls the image with the job token, so the package can stay private;
  - prod deploy jobs run only when `deploy/envs/prod.json` has `live: true`;
  - corrected runner registration steps.
- Ledger with every ruling (R1–R40), finding and fact for later tasks:
  `implementation/progress.md`.

## What's next (order and owners in HANDOVER.md)
1. **Team review** of PR #76 (code and docs), then merge into `cloud-project`.
2. **Every teammate's SSH key** in `infra/team-keys/` before the first apply. With
   only `clemens.pub`, nobody else could log in or add the others.
3. **Backup key pair (M3):** private key into the shared Proton Drive; commit only
   `deploy/db/backup/age.pub` (before prod).
4. **Task 16:** re-plan (p1 is stale since the handover changes), `plan_guard.sh`
   exit 0, team look at the plan, apply. Then:
   - `tofu plan` shows no changes;
   - Stage 1 snapshot unchanged;
   - `public_ip` into `deploy/envs/*.json`;
   - `collect_host_keys.sh` → `infra/known_hosts`;
   - runner registration with the owner token from the Proton Drive;
   - ops deploy.
   - Step 3 checks: user data starts with `1f 8b`, `cloud-init status` done, second
     plan clean, decide `delete_protection` on the data disks.
5. **Task 17:** staging proof. The first staging deploy needs `--no-drain` or no
   running game. Also: real-client game, restore drill, phone ntfy test, idle cold
   start at cpus 0.5.
6. **Task 18:** apply #2 with `-var enable_prod=true`, then one commit with
   `live: true` + `public_ip` + `age.pub` → that push deploys prod.
7. **Tasks 19–22:** game day and evidence, runbook and data protection record,
   report, presentation (17.12.).

Owner-only GitHub actions (runner token, environment secrets) use the fine-grained
token from the Proton Drive, as HANDOVER.md describes.

## Decisions / deviations since the plan was written
- The planning docs and this state file were local only until 03.12.; since then
  they are committed for the team review (user decision).
- Execution was subagent-driven. Branch model: Tasks 0–13 on `stufe2` with one PR
  into `cloud-project`; the rest from `cloud-project` after the merge.
- The Task 1 confirmation gate (brackettz's OK on dropping player names) is a merge
  gate (R8).
- Values changed during execution (already applied in PLAN and DESIGN):
  - Hikari `CONNECTIONTIMEOUT=3000`;
  - `UNHEALTHY_BEFORE_RESTART=30`, and paused counts as unhealthy;
  - Alertmanager critical alerts have `group_wait 5s`;
  - LogsDropped also counts Alloy rate-limit drops, and Alloy is scraped on every VM;
  - faults budget is 60 min;
  - cpus 0.5 is confirmed under load, with a final check on staging.
- Infrastructure added beyond the plan text:
  - `deploy` has sudo for exactly two root helpers, `team02-install-units` and the
    read-only `team02-host-facts`;
  - user data is shipped as base64gzip;
  - `live` in `deploy/envs/<env>.json` gates monitoring targets and prod deploys;
  - `DELIVERY_ENABLED` gates the self-hosted jobs (set to true);
  - team keys are excluded from the VM replacement hash.
- Accepted residual risks:
  - a newline in a player name can't be masked;
  - masking depends on Spring Boot's default log pattern;
  - there is no per-connection message rate limit;
  - the Spring Boot 4 migration is open (2 CVEs accepted until 31.01.2027);
  - a DISCONNECT followed by a close converts a player to AI twice (game code is
    frozen);
  - a removed team key stays usable on running VMs until the next
    `team_users.sh` run;
  - whether the CloudStack console shows `/etc/issue.d` is checked only at the
    first apply.
