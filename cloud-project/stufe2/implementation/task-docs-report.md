# Docs task report (09.12.2026)

Status: DONE_WITH_CONCERNS (one new GitHub finding, see S-22)

Commits on `stufe2` (local, not pushed):
- 4ff8f6f Evidence: S-22 GitHub settings, goal overview, pre-registered cloud checks
- 29ccbe8 Runbook, data protection record and report skeleton (drafts)
- 787163b Handover for the team: roster, PR rules, runnable Task 16/17 steps

Checks: `tests/check.sh unit` ALL PASSED on 787163b (and before the commits);
gitleaks on the staged changes of each commit clean. Two false positives were
fixed by rewording, not by allow-listing: the RFC 6455 sample WebSocket key in
the RUNBOOK probe (it now generates a random key) and a line in PLAN.state.md.
No cloud contact; the only GitHub calls were read-only (S-22).

## Created
- `cloud-project/stufe2/RUNBOOK.md` (English): who to ask, SSH, health checks,
  every alert with its meaning and action, deploy, rollback, backup and
  restore, the Task 17 staging proof step by step, team members (team_users,
  Grafana), runner re-registration, secret rotation table, VM replacement with
  the cmk re-attach, cutover, known traps. Values known only after the apply are
  marked TODO; cloud procedures are marked *untested*.
- `cloud-project/stufe2/DATENSCHUTZ.md` (German; Task 20 sets no language, and
  it feeds the report): the data inventory, retention, recipients, recovery
  targets, F-12, TOMs, residual risks. TODOs: legal basis, contact person,
  platform location.
- `cloud-project/stufe2/bericht_stufe2.md`: German skeleton with a writing guide
  as a comment (remove before submitting), the five headings, and the goals
  table (2, 4, 5, 6, 7, 8, 9, 10, 11, containers, SRE) pre-filled from local
  evidence: everything "teilweise", SRE "nicht erreicht (offen)".
- `evidence/2026-12-09_S-22.txt`, plus in `evidence/INDEX.md`: a goal → evidence
  overview, pre-registered entries for S-22 (with its result), C-02, D-03 staging,
  S-03, S-11/12, S-13..S-16, S-18 cloud, S-20, S-21, I-02..I-04, R-02 staging/R-03,
  R-04..R-06, F-03 staging cold start, F-11, O-01 phone, D-01, C-03, G-01 prod/G-02,
  P-01..P-04, F-21..23, A-01, K-01, GD-01/PM-01, D-02.

## Changed
- HANDOVER.md rewritten as the single entry point: grading and deadlines, team
  table and suggested roles, Proton Drive (download-only; the age private key
  goes to a channel the team owns), PR rules, brackettz' merge gate, age.pub
  before the first staging deploy, the full Task 16 command block, the
  public_ip + known_hosts PR before the runner, a console fingerprint fallback
  that labels an unverified key as unverified, and the ruleset fix command.
- PLAN.md: the "local only" line; the citation rule; the SSH budget; a schedule
  09.–17.12. by role with plan B; cut and never-cut lists ("pipeline with gate");
  catalogue rows F-11, S-22, C-01..03, D-01, A-01; R41 wording in Task 13, 18, 19
  and 22; "the user" → "the team"/"repo owner"; Task 15 (M6 skipped, S-22,
  age.pub timing); Task 16 Step 0 and Step 2; Task 17 Steps 3 and 4 rewritten to
  match the code.
- DESIGN.md: M2/M3 (Proton Drive and the age key's channel), M4.6 (real check
  names plus the S-22 note), M6 skipped, D7/§6/SLO table/§8 step 5/§9 per R41,
  D8 citation rule, Phase 3.
- PLAN.state.md aligned. `infra/README.md`: snapshot labels before-p1/after-p1,
  boot test "recommended, not required for docs-only changes".
  `implementation/global-constraints.md`: an override note.
  `implementation/README.md`: R1–R41. `implementation/progress.md` refreshed
  from the ledger, after the new ledger lines were added (roster correction,
  S-22, code facts, docs round).

## Findings worth knowing
1. **S-22: the ruleset `cloud-project` (id 28614580) has an empty
   `conditions.ref_name.include`, so it applies to no branch.**
   `rules/branches/cloud-project` returns `[]`. What protects the branch is
   classic branch protection: 1 approval, no force push, no deletion,
   `enforce_admins` false, and no required checks. "Build & Test" and "Lint" are
   therefore NOT enforced, contrary to the brief. The fix (a PUT setting
   `include ["refs/heads/cloud-project"]` with the owner token) is documented
   in HANDOVER but was not run, because no GitHub writes were allowed. INDEX
   C-01 got a correction: "a failing check blocks the PR" is not proven on
   GitHub.
2. The brief suggested `docker kill` for the kill test. Docker treats that as a
   manual stop, and the restart policy does not act (tests/faults/lib.sh
   crash()). The staging procedure uses `docker exec … kill -SEGV 1`.
3. A crash that heals in under 12 s never pages, because `GameInstanceDown`
   waits `for: 1m`. The phone alert (F-11/O-01) therefore uses a hung container
   with the autoscaler timer stopped. This is documented in RUNBOOK §8 Step 4b
   and in the F-11 catalogue row.
4. The first staging deploy needs no `--no-drain`: the Traefik refusal applies
   only while games are running. If the flag is ever needed, it is the
   `no_drain` input of the Delivery workflow.
5. Team users have NOPASSWD sudo, so the backup trigger
   (`systemctl start labyrinth-backup.service`), the fingerprint
   (`sudo -u deploy` + `db/lib.sh owner_exec`) and the restore all run over SSH.
   The fingerprint command was tested against stubs only.
6. The PR #76 merge run will fail at SSH once the runner exists (no known_hosts
   in its commit). HANDOVER says to cancel it and let the newest waiting run go.

## Open
- The ruleset fix and the S-22 re-run (owner token).
- The cloud procedures are untested until the first apply. That includes the
  RUNBOOK commands, the cmk re-attach, runner deletion and the rotation steps
  (D-02 tests them).
- No helper script was added (documentation only).
- Dependabot security updates are off (an observation in S-22, not acted on).
- Clemens: shorten or revoke the owner token (expires 2027-03-08).
