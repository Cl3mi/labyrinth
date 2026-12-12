# State: Stufe 2 Implementation Plan

Plan: `cloud-project/stufe2/PLAN.md` (spec: `DESIGN.md`, same folder). Handover
guide for the team: `HANDOVER.md` (read that first; it is the entry point).
Position (09.12.): Tasks 0–14 done, Task 15 done except the backup key pair (and
S-22 found the branch ruleset applying to no branch), Task 16 Step 1 (plan) done
but stale; next: merge PR #76, key and `age.pub` PRs, then Task 16 Step 2 (first
apply). Report due Mon 14.12., presentation Thu 17.12.

## Completed task IDs
- 0–13 (executed in order 0–9, 11, 10, 12, 13), 14
- 15 except M3 (backup key pair); the lecturer mail (M6) is skipped; S-22 recorded
  (FAIL in part, see below)
- 16: Step 1 (plan p1 reviewed on 03.12., stale) and Step 4b (BackupMissing gate)
- 20, 21: drafts only (`RUNBOOK.md`, `DATENSCHUTZ.md`, `bericht_stufe2.md` skeleton)

## What's done
- Phase 0 (Tasks 0–13): built and tested locally, every task reviewed until clean,
  whole-branch final review clean. Test levels unit, image, stack, full, faults and
  boot pass; CI is green on PR #76 (C-01).
- Task 14: RC-01 PASS (the Stage 1 autoscaler matches lobby entries only by
  `ws://172.16.20.14:`); Stage 1 baseline snapshot taken.
- Task 15:
  - the S3 buckets exist (bucket default encryption removed, because the object
    store has no key for it);
  - GitHub environments with their secrets, the repo variable `DELIVERY_ENABLED`
    (true), deployment branches,
    secret scanning, push protection, fork approval are set; production has no
    required reviewers (decision of the repo owner, ruling R41: the gate before
    prod is the reviewed merged PR plus `live`);
  - **S-22 (09.12., `evidence/2026-12-09_S-22.txt`): the ruleset `cloud-project`
    has an empty branch condition and applies to no branch.** Only the classic
    protection is in force (1 approval, no force push, no deletion); the CI
    checks are not required by GitHub. Fix with the owner token (HANDOVER), then
    repeat S-22.
- Handover preparation (08.12.): team keys don't rebuild VMs (`team_users.sh`
  syncs running VMs); host keys in `infra/known_hosts`; private image pull with the
  job token; prod deploy jobs only with `live: true`; corrected runner steps.
- Team keys of brackettz and chrispl01 committed (09.12.).
- Docs round (09.12.): HANDOVER rewritten (team, roles, grading, PR rules, order,
  full Task 16 commands, console fingerprint fallback); RUNBOOK and DATENSCHUTZ
  drafts; German report skeleton; INDEX with a goal → evidence overview and every
  open cloud check pre-registered; PLAN schedule 09.–17.12., Task 16/17 steps made
  runnable, "approval" wording aligned with R41.
- Ledger with every ruling (R1–R41), finding and fact for later tasks:
  `implementation/progress.md`.

## What's next (who and when: PLAN.md "Schedule and owners"; how: HANDOVER.md)
1. **Merge PR #76:** Thomas (brackettz) confirms the player-name gate (Task 1 Step
   0), a teammate who is not the author approves, CI green (team rule until the
   ruleset is fixed).
2. **Fix the ruleset** with the owner token, repeat S-22.
3. **Before the first apply:** keys of Fabian, Miralem, Romed in
   `infra/team-keys/`; backup key pair (M3): private key in the team's own private
   channel, `deploy/db/backup/age.pub` merged **before the first staging deploy**
   (without it staging gets no backup units and the restore drill can't run).
4. **Task 16:** re-plan, guard, team look, apply, `tofu plan` clean, Stage 1
   snapshot diff empty; one PR with `public_ip` + `infra/known_hosts`, merged
   before the runner is registered; runner; cancel the stale queued run; ops
   deploy; Step 3 checks (user data `1f 8b`, `cloud-init status` done, second plan
   clean, `delete_protection` decision), S-20.
5. **Task 17:** `RUNBOOK.md` §8 (staging proof from a laptop over SSH; no workflow
   does backups or faults on staging).
6. **Task 18:** apply #2 with `-var enable_prod=true`, then one PR with
   `live: true` + prod host keys → that merge deploys prod; A-01 starts.
7. **Tasks 19–22:** P-01, game day, A-01 at 13.12. 20:00 (window about one day,
   report it as measured), report (QM review Sun 13.12., submit Mon 14.12.),
   presentation 17.12. Plan B if the cloud slips: goals "teilweise erreicht" with
   local evidence, cloud steps as open points.

## Decisions / deviations since the plan was written
- The planning docs and this state file were local only until 03.12.; since then
  they are committed for the team review (decision of the repo owner). Citing
  DESIGN sections and D-IDs is fine now; the report still explains each decision
  in its own words.
- Execution was subagent-driven. Branch model: Tasks 0–13 on `stufe2` with one PR
  into `cloud-project`; the rest from `cloud-project` after the merge, in small
  reviewed PRs.
- The Task 1 confirmation gate (brackettz's OK on dropping player names) is a merge
  gate (R8).
- Task 17's backup, restore and fault steps run from a laptop through ops (team
  user, sudo), not through the runner; `kill_container.sh` stays a local test.
  The staging crash uses `kill -SEGV 1` (Docker does not restart a container after
  `docker kill`).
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
    first apply (fallbacks in HANDOVER; an unverified key is reported as such);
  - no human checkpoint between staging and prod within one delivery run (R41).
