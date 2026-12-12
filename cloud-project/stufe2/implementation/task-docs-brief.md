# Docs task: make the handover complete for the team (documented goal 10)

Context: Clemens (repo owner, Cl3mi) is unavailable until the hand-in. The team
finishes Stage 2 from the repo alone. Today is 09.12.2026. Report due **Mon 14.12.**
(4–8 pages, German, outline from the course slides: 1 Zielerreichung, 2 Umsetzung und
Entscheidungen, 3 Architektur, 4 Verifikation, 5 Offene Punkte und Reflexion; quality
and traceability over length), presentation **Thu 17.12.** (15 min). Report 10 %,
presentation 15 % of the grade. The first cloud apply has not happened yet.

Team (confirmed by Clemens):

| Person | GitHub | CloudStack | SSH key in repo |
|---|---|---|---|
| Clemens Huber (absent) | Cl3mi (owner) | c.huber | clemens.pub |
| Thomas Klammer | brackettz | th.klammer | brackettz.pub |
| Chris Plattner | chrispl01 | ch.plattner | chrispl01.pub |
| Fabian Egger | fabi-egger | fa.egger | – |
| Miralem Djedovic | miralemd10 | m.djedovic | – |
| Romed Kelmer | MCIkero | r.kelmer | – |

Sudashiii (GitHub collaborator) is not in the team. Roles are suggestions the team
confirms; mandatory course roles: Gruppenmanagement, Schriftführung,
Qualitätsmanagement.

Facts: PR #76 needs 1 approving review from someone other than the author plus the
checks "Build & Test" and "Lint"; Cl3mi can't approve while absent. Production has no
required reviewers (Clemens' decision); ruling R41: the "approval" before prod is the
reviewed merged PR plus the `live` gate in `deploy/envs/prod.json`. The owner token
in the Proton Drive file `team02-shared.env` is commented out and expires 2027-03-08
(Clemens is asked to shorten it to just after the hand-in or revoke it then). The
Proton Drive is created by Clemens (password-protected link, likely download-only):
uploads by teammates may not be possible → the age private key goes to the team's own
shared channel decided by the team (e.g. a Proton Drive the creator of the key owns,
shared with the others) — say that explicitly.

## Audit findings to resolve (from a teammate-view audit)

Blocking gaps:
1. HANDOVER "Order" step 1: add brackettz' OK as a merge gate (Task 1 Step 0, R8) and
   the PR rules (1 approval by a teammate who is not the author; required checks
   "Build & Test" and "Lint"); every later PR (keys, public_ip + known_hosts,
   live: true) also needs a teammate's approval. Fix DESIGN M4.6 ("`ci` (all jobs)").
2. HANDOVER new section "Team" with the table above plus Proton access, and roles
   (suggested: apply operator = someone with CloudStack membership, VPN, merged key and
   env file, e.g. Chris or Thomas; backup operator; reviewer; report lead; QM review;
   presentation). Correct progress.md's "not confirmed as team" by a new ledger line
   (don't rewrite history).
3. age.pub must be committed **before the first staging deploy**: `deploy/scripts/
   deploy.sh` (~212–223) deploys staging without backup units when it is missing, and
   the staging restore drill (never-cut) then has nothing to restore. Fix HANDOVER
   order and PLAN.
4. Proton Drive: who can upload; the age private key channel (see facts).
5. Task 17 staging steps are not runnable as written (PLAN Task 17: "backup.sh staging
   (via the runner)", "kill_container.sh on staging (via the runner)" — no workflow
   does that; kill_container.sh is wired to the local stack). Write a concrete,
   correct manual procedure in HANDOVER (or RUNBOOK), checked against the code:
   trigger the backup unit on app-staging over SSH (find the real unit name in
   deploy/db/backup/ and the install path), restore drill with
   `tools/restore_from_laptop.sh staging latest <key> team02-app-staging` (host alias
   from the infra/README SSH config) + `tools/db_fingerprint.sql`, kill test (`docker
   kill` of the game-1 container via SSH, timing, phone ntfy alert), `tests/check.sh
   remote staging --public` (check the real flags in tests/levels/remote.sh), rollback
   (Actions → delivery → Run workflow with `digest` + `no_drain`; check the input
   names). Optionally a tiny helper script if it makes this reliable — only if you test
   it locally; otherwise documentation only. Fix PLAN Task 17 text accordingly.
6. Task 16 order: one PR with `public_ip` (deploy/envs/{staging,prod}.json) +
   `infra/known_hosts`, merged before the runner is registered; full command block in
   HANDOVER (load env, `cd infra`, `tofu init`, `stage1_snapshot.sh before-p1`, plan,
   guard, apply, `tofu plan` no changes, `after-p1`, diff); consistent snapshot labels
   across HANDOVER/infra README/PLAN; first staging deploy needs `--no-drain` (check
   how that is passed: workflow input?); infra README's "boot before every apply" vs
   the cut list → say it's recommended, not required, for docs-only changes.
7. Console fingerprint fallback: if the console doesn't show it, don't accept an
   unverified key; alternatives (e.g. ask the platform staff / lecturer, or compare via
   a second independent path) — be honest that it is unverified.

Stale or contradictory statements to fix:
- PLAN.md line ~34 "All three are local only and never committed".
- PLAN.md "Schedule and owners": replace with a schedule from 09.12. to 17.12. by role
  with the suggested people (team confirms), e.g.:
  Wed 09.12. review + approve PR, brackettz gate, merge; key PRs; age key; report
  skeleton · Thu 10.12. Task 16 apply, host keys, runner, ops; report ch. 2–3 from local
  evidence · Fri 11.12. staging deploy, restore drill, kill test + phone alert, scans,
  S-03; start RUNBOOK + DATENSCHUTZ · Sat 12.12. prod apply + live; G-01/G-02, P-01,
  K-01; full report draft · Sun 13.12. R-05, A-01 until 20:00, QM review (every claim
  has an evidence ID) · Mon 14.12. submit · 15.–16.12. short game day, fallback clips,
  deck, rehearsal 16.12. · Thu 17.12. presentation. Plus a plan B: if the cloud slips,
  the report states goals as "teilweise erreicht" with local evidence and the cloud
  steps as open points — never claim without evidence.
  Update the cut list / never-cut list ("pipeline with approval" → "pipeline with gate
  (reviewed PR + live)").
- "Approval" wording everywhere prod is meant (R41): DESIGN §6 goal 7, rollback SLO,
  §8 Phase 2 step 5, §9; PLAN C-03, D-01, Task 13 "required reviewers", Task 17 Step 4,
  Task 19 Step 8, Task 22 DEMO step 2, S-22 "env reviewers".
- Agent wording "the user" meaning Clemens ("show the plan to the user", Task 20
  Step 3, cutover "decided with the user") → "the team".
- Task 15: mark M6 (lecturer mail) skipped; create the S-22 evidence file from
  read-only `gh api` checks (environments + branch policies, secret NAMES per
  environment, repo variables, secret scanning/push protection, fork approval, ruleset)
  — read-only GitHub calls are allowed; no values.
- A-01 window: go-live → 13.12. 20:00 is ~1 day; state it honestly (report the
  measured window and its length).
- DESIGN M3 "team password manager" vs Proton Drive: align.
- The "committed files never cite DESIGN/decision IDs" rule is obsolete now that the
  docs are committed (Task 21 even lists D1–D15): update the rule in PLAN Global
  Constraints / global-constraints copy: citing DESIGN sections and D-IDs is fine now;
  the report should still explain each decision in its own words.

Missing documents (create):
- `cloud-project/stufe2/bericht_stufe2.md`: German report skeleton with the five
  headings from the slides, a goals table (rows: goals 2, 4, 5, 6, 7, 8, 9, 10, 11,
  container, SRE; columns: Ziel, Umsetzung, Nachweis (evidence ID), Status
  erreicht/teilweise/nicht, Messwert) pre-filled with what local evidence supports
  TODAY (e.g. from evidence/INDEX.md: ST-00, M-00/M-01, R-02-local, R-07, R-08, S-18
  (RustFS), F-01..F-12, S-01/S-02/S-19, G-01 local, C-01, P-00, B-01..05, I-01, I-05,
  RC-01, D-03 local) with status "teilweise" where the cloud proof is open; TODO
  markers for cloud evidence; short writing guide at the top (follow
  `cloud-project/project_report.md`, the German Stage 1 report, for tone/structure;
  each claim needs an evidence ID; 4–8 pages). Keep the skeleton honest: never mark
  "erreicht" without evidence.
- `evidence/INDEX.md`: pre-registered entries (goal, check, pass, negative control,
  evidence file name, Result: open) for the remaining IDs in PLAN's catalogue that have
  no entry yet (S-03, S-13–16, S-20–22, R-03–05, F-11, D-01, A-01, K-01, P-01, G-02,
  I-02–04, C-02/C-03 as applicable — check PLAN's test catalogue for the exact list and
  definitions), and a goal → evidence-ID overview table at the top.
- `cloud-project/stufe2/RUNBOOK.md` and `cloud-project/stufe2/DATENSCHUTZ.md` drafts
  (Task 20 deliverables; PLAN Task 20 says what they must contain — follow it):
  RUNBOOK at minimum: where alerts go and what each alert means → action, rollback,
  restore, adding/removing a team member (team_users.sh), runner re-registration,
  checking staging/prod health, reaching VMs (ssh config), who to ask. DATENSCHUTZ:
  from DESIGN's data-protection section (data inventory, purposes, retention, no
  player names, log masking). Mark values only known after the apply as TODO.
  Language: PLAN Task 20 decides (check; German if it says so).
- HANDOVER: a short "Grading and deadlines" section near the top (deadlines,
  weights, report outline, what counts: traceability, evidence IDs), and links to all
  new files. Keep HANDOVER the single entry point; keep it readable (move long
  procedures to RUNBOOK and link them).
- PLAN.state.md: align with all of the above.

## Rules
No cloud contact (no CloudStack, SSH, tofu backend, S3). Read-only `gh api` calls for
S-22 are allowed; no GitHub writes. No secrets anywhere (scan staged changes with
gitleaks via tests/lib/tools.sh). No code behaviour changes unless needed for a
documented procedure and then tested. Check every command you document against the
code. `tests/check.sh unit` → PASS before committing. Commit locally (trailer
`Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`), never push, never stage
`.superpowers/` or the 4 untracked teammate files. Refresh
`cloud-project/stufe2/implementation/progress.md` from
`.superpowers/sdd/PLAN/progress.md` at the end. Report to
`.superpowers/sdd/PLAN/task-docs-report.md`; reply ≤ 12 lines.
