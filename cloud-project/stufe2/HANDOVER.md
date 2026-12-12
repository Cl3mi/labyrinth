# Stage 2: how to continue (team handover)

**Start here.** This is the single entry point for finishing Stage 2 without
Clemens, who started it and is unavailable until the hand-in. It says who is in
the team, what is graded when, where things stand, what you need on your laptop
and in which order to work. Long procedures live in `RUNBOOK.md`, the tasks in
`PLAN.md`, the current position in `PLAN.state.md`.

Rule for everything you write (report, evidence, slides): **no result without an
evidence ID** from `evidence/INDEX.md`.

## Grading and deadlines

| When | What | Weight |
|---|---|---|
| **Mon 14.12.** | Report Stage 2, German, 4–8 pages (skeleton: `bericht_stufe2.md`) | 10 % |
| **Thu 17.12.** | Presentation, 15 min, with demo (rehearsal Wed 16.12.) | 15 % |

Report outline (course slides): 1 Zielerreichung, 2 Umsetzung und
Entscheidungen, 3 Architektur, 4 Verifikation, 5 Offene Punkte und Reflexion.
What counts is quality and traceability, not length: every claim traceable to a
measured result with its evidence ID, failed runs included, "erreicht" only
where the evidence exists. The day-by-day plan, with plan B if the cloud slips,
is in `PLAN.md` → "Schedule and owners".

## Team

| Person | GitHub | CloudStack | SSH key in repo |
|---|---|---|---|
| Clemens Huber (absent until the hand-in) | Cl3mi (repo owner) | c.huber | `clemens.pub` |
| Thomas Klammer | brackettz | th.klammer | `brackettz.pub` |
| Chris Plattner | chrispl01 | ch.plattner | `chrispl01.pub` |
| Fabian Egger | fabi-egger | fa.egger | – (add yours) |
| Miralem Djedovic | miralemd10 | m.djedovic | – (add yours) |
| Romed Kelmer | MCIkero | r.kelmer | `romed.pub` |

All six have write access on GitHub. (Sudashiii is a collaborator on the repo,
not a team member.)

**Roles are suggestions; the team confirms them in its first meeting.** The
course requires Gruppenmanagement, Schriftführung and Qualitätsmanagement; the
work needs the others.

| Role | Does | Suggested |
|---|---|---|
| Gruppenmanagement | runs the schedule, decides what is cut | TODO (team) |
| Apply operator | Task 16/18 applies, host keys, runner registration; needs CloudStack project membership, VPN, a merged key, the env file | Chris or Thomas (their keys are already in the repo, and both are CloudStack project members, checked 09.12.) |
| Backup key holder | creates the age key pair, keeps the private key, runs the restore drill | TODO (team) |
| Reviewer of the day | approves PRs (never their own) | rotating |
| Schriftführung / report lead | `bericht_stufe2.md`, collects evidence IDs | TODO (team) |
| Qualitätsmanagement | QM review of the report on Sun 13.12.: every claim has an evidence ID | TODO (team), not the report lead |
| Presentation | deck, demo, fallback clips | TODO (team) |

## Where we are (12.12.2026, evening)

**Start here for the meeting on 13.12.: `MEETING_2026-12-13.md`** (state, decisions,
who does what). PR #76 is merged into `cloud-project` (18:54 UTC, squash); keep
branch `stufe2` for its history. The first deploy from `cloud-project` waits for
Romed's key on the VMs (`team_users.sh`, then re-run the failed jobs).

| Part | Tasks | Status |
|---|---|---|
| Everything built and tested locally | 0–13 | done, reviewed, CI green (C-01) |
| Read-only recon of Stage 1 | 14 | done (RC-01 pass) |
| Manual setup (keys, buckets, GitHub) | 15 | done; backup key pair made 12.12. (private key with Clemens); S-22 re-run passes |
| First apply: network, ops, staging | 16 | **done 12.12.**; runner `team02-ops` online; ops stack deployed |
| Staging live and proven | 17 | **done 12.12.** except S-03 (two laptops) and D-01 (after the merge) |
| Prod | 18 | **live since 12.12. 15:50 UTC** (C-03, S-16, G-01, G-02 pass); R-05 on 13.12. |
| SLO check, game day, evidence | 19 | P-01 pass (p95 48 ms), K-01 estimate; A-01 runs until 13.12. 20:00; game day open |
| Runbook, data protection record | 20 | updated after go-live; S-21 pass; D-02 open; DATENSCHUTZ: contact and legal basis for the team |
| Report | 21 | chapters 1–5 written with the results; A-01 value, reflection and QM review open |
| Presentation and demo | 22 | 17.12. |

The cloud was verified **before** the merge (decision of Clemens, ruling R42 in
`implementation/progress.md`): a short-lived branch `stufe2-verify` (= `stufe2` +
one commit that let the deploy jobs run on it) was added to the environments,
used for every deploy on 12.12., and then deleted together with its environment
policies. Everything that runs in the cloud is the code on `stufe2`. Stage 1
(`team02-game-01`) stayed untouched (I-05) until go-live and was **parked on 12.12.
evening** (PK-01): root snapshot + template kept, VM deleted, network/IP/firewall
kept. That freed 4 GB RAM and 2 vCPU; RUNBOOK §13 brings it back in ~5 min.

## What to read

| File | What it is |
|---|---|
| `RUNBOOK.md` | operating Stage 2: SSH, health, every alert → action, deploy, rollback, backup and restore, **the staging proof step by step**, team members, secrets, VM replacement |
| `bericht_stufe2.md` | German report skeleton, goals table pre-filled from today's evidence |
| `DATENSCHUTZ.md` | record of processing activities (German draft) |
| `evidence/INDEX.md` | every test: criterion, negative control, result; goal → evidence overview at the top; the cloud checks pre-registered at the end |
| `PLAN.md` | tasks 0–22 step by step, the test catalogue, the schedule 09.–17.12. |
| `PLAN.state.md` | current position, what's next |
| `DESIGN.md` | what Stage 2 is and why (architecture, ports, data protection, manual steps in §8) |
| `implementation/IMPLEMENTED.md` | per task: what was built, where, why (start here for the code) |
| `implementation/progress.md` | the ledger: review findings, fixes and every decision taken on the team's behalf (R1–R41, each with its cost if wrong) |
| `CHANGELOG.md` | what changed where and why |
| `../../infra/README.md`, `../../deploy/README.md`, `../../infra/team-keys/README.md` | tofu, the deploy, team keys |

## Shared secrets

Never in git, chat or the team doc.

**Clemens' Proton Drive folder.** He shares it as a password-protected link; if
you don't have link and password, ask a teammate who has them (in person or by
private message, never in the team doc). It is most likely **download-only**: you
can read it, you probably cannot upload. It holds `team02-shared.env` (S3 keys,
state passphrase, the owner token commented out, placeholders for your own
CloudStack keys) and a note with the ntfy topic and the Grafana admin login.

| Item | Needed for |
|---|---|
| S3 access key and secret key (`AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`) | tofu state, backups, restore drill |
| tofu state passphrase (`TF_VAR_state_passphrase`) | any tofu command against the real state |
| ntfy topic | subscribe in the ntfy app (server ntfy.sh) to get alerts |
| Grafana admin user and password | first Grafana login, then personal accounts |
| `GH_OWNER_TOKEN` (commented out in the env file) | owner-only GitHub actions (last section). Expires 2027-03-08; Clemens is asked to shorten it to just after the hand-in or revoke it then |

**The age backup private key does not go there** (you probably can't upload).
The team picks one private channel of its own for it, e.g. a Proton Drive folder
owned by whoever creates the key, shared with the others. Note in the team doc
*where* it is, never the key itself. Whoever creates it makes sure at least two
teammates can open it.

Not shared, each person has their own:
- **CloudStack API keys:** cloud.dibse.at → your user name → Profile → Generate
  keys (this invalidates your old pair).
- **SSH key:** your own; the public half goes into `infra/team-keys/<user>.pub`.

The DB passwords, deploy keys and other pipeline secrets exist only as GitHub
environment secrets; nobody needs them by hand.

## Laptop setup

1. VPN: NetBird connected (`netbird up`).
2. Tools: `docker`, `tofu` (OpenTofu ≥ 1.10), `aws` (AWS CLI), `age`, `gh`, `cmk`
   (CloudMonkey binary from github.com/apache/cloudstack-cloudmonkey/releases into
   `~/.local/bin/cmk`), `curl`, `nmap`. The test scripts fall back to pinned
   containers for k6, trivy, aws, age and others; tofu and cmk are used directly
   against the cloud.
3. Env file outside the repo, mode 600: copy `team02-shared.env` to
   `~/.config/team02/env` and fill in your own CloudStack keys:
   ```sh
   export CLOUDSTACK_API_URL=https://cloud.dibse.at/client/api
   export CLOUDSTACK_API_KEY='<your API key>'
   export CLOUDSTACK_SECRET_KEY='<your secret key>'
   export AWS_ACCESS_KEY_ID='<from Proton Drive>'
   export AWS_SECRET_ACCESS_KEY='<from Proton Drive>'
   export TF_VAR_state_passphrase='<from Proton Drive>'
   ```
   Single quotes matter (unquoted special characters break the file). Load it
   with `. ~/.config/team02/env`.
4. `cmk set url "$CLOUDSTACK_API_URL"; cmk set apikey …; cmk set secretkey …`;
   `cmk list projects` must show `team02` (if not, you are not a member of the
   CloudStack project yet: ask the lecturers).
5. `tests/check.sh unit` passes (1–2 min).
6. Once the VMs exist: the `~/.ssh/config` block from `infra/README.md` ("SSH
   from your laptop").

## Your SSH key on the VMs

Put your public key into `infra/team-keys/<user>.pub` (lower-case user name, one
key line, not root/deploy/runner/ubuntu) in a pull request. `brackettz.pub` and
`chrispl01.pub` were taken from your public GitHub keys on 09.12.; if you use
another key, replace your file. **Fabian, Miralem: add yours before the
first apply,** then the new VMs have you from the start. Later works too: a
member with access adds you with `infra/scripts/team_users.sh` (order in
`RUNBOOK.md` §9). Key changes never rebuild a VM.

## Pull requests (every change)

Once PR #76 is merged, all work goes through small PRs into `cloud-project`:
- **one approving review by a teammate who is not the author** (GitHub enforces
  this; Clemens can't approve while absent);
- **CI green: "Build & Test" and "Lint" must pass before you merge.** GitHub does
  *not* enforce this today: S-22 (09.12.) found that the ruleset listing these
  checks applies to no branch. Treat it as a hard team rule, and fix the ruleset
  with the owner token (last section);
- the key PRs, the `public_ip` + `known_hosts` PR and the `"live": true` PR need
  that approval too: **the reviewed, merged PR plus `live` is the only gate
  before prod** (production has no required reviewers, a team decision).

Record results in `evidence/` and `evidence/INDEX.md`, cloud-side changes in
`CHANGELOG.md` (date, what, why, command).

## Order of work

Who does what when: `PLAN.md` → "Schedule and owners". From 12.12. on:

1. **Merge PR #76.**
   - Thomas (brackettz) confirms in the PR that nothing planned needs stored
     player names (the V3 migration drops them; `PLAN.md` Task 1 Step 0). This
     is a merge gate. Prod already runs without the names; if he objects, say so
     before the merge.
   - A teammate who is not the author reviews and approves; CI green; merge.
   - The merge pushes to `cloud-project` and starts a delivery run (staging, then
     prod with a drain rollout) and the ops run, with the same code that runs
     now. Save that run as the final C-02/C-03 evidence.
2. **Right after the merge: D-01 rollback drill** (`RUNBOOK.md` §6): Actions →
   Delivery → Run workflow with the digest before the merge's build; time it
   (< 5 min). This only works now, because "Run workflow" needs the workflow on
   the default branch (`cloud-project`).
3. **Open checks** (criteria fixed in `evidence/INDEX.md`):
   - R-05 on 13.12. morning: the first nightly prod backup exists, `BackupTooOld`
     silent;
   - A-01 at 13.12. 20:00: read the availability since go-live
     (12.12. 15:50 UTC) and write it into INDEX and chapter 1 of the report;
   - S-03 with two laptops and the real client; O-01 phone screenshot; P-01
     Grafana screenshots (a second laptop if possible);
   - Task 19 Step 7: a teammate repeats the restore drill (R-03) and the crash
     test (F-11) from `RUNBOOK.md` §8;
   - D-02: a teammate follows RUNBOOK "replace a VM" and "rotate the DB app
     password" on staging using only the doc;
   - K-01: replace the estimate with the quota statement once the platform has
     billed the days from 11.12. on; GD-01/PM-01 game day if time allows.
4. **Team keys:** Fabian, Miralem, Romed: add `infra/team-keys/<you>.pub` by PR
   (Romed: PR #77), then one person runs `infra/scripts/team_users.sh` (no VM
   rebuild needed).
5. **Report** (`bericht_stufe2.md`): A-01 value, reflection, QM review (every
   claim has an evidence ID), submit Mon 14.12.; then slides and demo for 17.12.

The sections below show how each cloud step was done; they are the reference for
repeating one (e.g. after rebuilding a VM).

### Task 16: the first apply, command by command

Before: `tests/check.sh boot` (QEMU, 20 min) is **recommended before an apply that
changes cloud-init or a file embedded in it, not required for docs-only
changes.** The last boot run passed on 08.12. with today's cloud-init (commit
789851b; evidence B-01..B-05, F-10, D-03 dated 2026-12-08); since then only team
key files changed, and the boot test uses its own test key instead.

```sh
. ~/.config/team02/env
git switch cloud-project && git pull
cd infra
tofu init
../infra/scripts/stage1_snapshot.sh before-p1          # evidence/<date>_I-05-before-p1.json
tofu plan -var enable_prod=false -out p1                # the plan of 03.12. is stale
../infra/scripts/plan_guard.sh p1                       # must exit 0; no ALLOW_* overrides here
tofu show p1 | less                                     # the team looks at it: only creates
tofu apply p1
tofu plan -var enable_prod=false                        # must say "No changes." (I-02)
../infra/scripts/stage1_snapshot.sh after-p1
diff ../cloud-project/stufe2/evidence/<date>_I-05-before-p1.json \
     ../cloud-project/stufe2/evidence/<date>_I-05-after-p1.json   # must be empty (I-05)
tofu output public_ip
```
The snapshot files carry the UTC date (a `before-p1` file from 03.12. already
exists; yours gets today's date; if midnight UTC passes between the two, the
dates differ). Save the plan text, scrubbed, as `evidence/<date>_I-01.txt`, and
the resource IDs in CHANGELOG. Then, on a branch:

1. Put the `public_ip` value into `deploy/envs/staging.json` **and**
   `deploy/envs/prod.json` (today `"public_ip": "s2-ip-unset"`).
2. Read the ops host key fingerprint on the console: CloudStack UI → Compute →
   Instances → `team02-ops` → View console; the ED25519 line above the login
   prompt, `256 SHA256:… root@team02-ops (ED25519)` (press Enter if the prompt
   was drawn before it).
3. From the repo root: `infra/scripts/collect_host_keys.sh --ops-fingerprint SHA256:…`.
   It reads the IP from `deploy/envs/staging.json` (so step 1 first) and writes
   `infra/known_hosts` for ops and app-staging.
4. Commit both JSON files and `infra/known_hosts` in **one PR**; a teammate
   approves; merge.

**If the console does not show the fingerprint, do not accept an unverified key.**
In this order:
- press Enter on the console again; give cloud-init a few minutes (the file is
  written at first boot);
- ask the platform staff (Stefan Gschirr) whether they can show the VM's console
  or its SSH host key from the platform side;
- only if neither works in time: two teammates each run, from their own laptop
  and VPN connection, `ssh-keyscan -t ed25519 <s2-ip> | ssh-keygen -lf -` and
  compare over a separate channel. Equal values rule out an attacker on one
  laptop's path, **not** one on the platform side. The key is then
  **unverified**: say so in CHANGELOG, in the I-01 evidence and in the report.

### Register the runner (Task 16 Step 4)

Needs the owner token (last section) for a registration code valid one hour, and
one SSH session to ops as your team user:
```sh
read -rs GH_TOKEN && export GH_TOKEN && gh api -X POST repos/Cl3mi/labyrinth/actions/runners/registration-token -q .token; unset GH_TOKEN
ssh <you>@<s2-ip>
read -rs RUNNER_TOKEN          # paste the registration code, Enter
sudo -u runner bash -c 'cd /opt/actions-runner && ./config.sh --unattended --url https://github.com/Cl3mi/labyrinth --token "$0" --labels team02,ops --name team02-ops' "$RUNNER_TOKEN"
unset RUNNER_TOKEN
sudo bash -c 'cd /opt/actions-runner && ./svc.sh install runner && ./svc.sh start'
```
At the first silent prompt paste the owner token; `gh` prints the registration
code; paste that at the `RUNNER_TOKEN` prompt on ops. `config.sh` refuses root
and works in its own directory (owned by `runner`); `svc.sh` needs root and
installs a service that runs as `runner`. `read -rs` keeps both tokens out of
your shell history; while `config.sh` runs, the code is briefly in the process
list and sudo's log on ops, which is acceptable (it works once and expires after
an hour).

**What happens next:** the queued deploy jobs start. The oldest run (from the
PR #76 merge) predates `known_hosts` and fails at its first SSH connection;
cancel it (Actions → the run → Cancel run) and the newest waiting run starts with
everything. If no run is left waiting (GitHub cancels jobs after 24 h in the
queue), start one: Actions → Delivery → Run workflow on `cloud-project`, and the
same for "Ops stack". The first staging deploy needs no `no_drain`: the deploy
refuses to recreate Traefik only while a game runs, and nothing runs on a fresh
VM. Then the rest of Task 16 (`PLAN.md`): S-20, the Step 3 user-data checks, the
`delete_protection` decision for the data disks, Grafana personal accounts
(`RUNBOOK.md` §9).

### Task 17 onwards

- **Task 17:** `RUNBOOK.md` §8, step by step (pipeline proof, per-IP limit with two
  laptops, backup and restore drill, crash test, phone alert, cold start,
  rollback, scans, VM replacement). The pass criteria are already fixed in
  `evidence/INDEX.md`.
- **Task 18:** apply #2 with `-var enable_prod=true` (the block above with `p2` and
  `before-p2`/`after-p2`), then one PR with `"live": true` in
  `deploy/envs/prod.json` and the prod host keys
  (`collect_host_keys.sh db-prod app-prod`); its merge deploys prod (`PLAN.md`
  Task 18).
- **Tasks 19–22:** `PLAN.md`. A-01's window runs from go-live to 13.12. 20:00, about
  one day instead of seven: report the measured window and its length.

### If something fails

- `tests/check.sh <level>` collects logs into `tests/out/<run>/`; the same command
  runs in CI, so a red CI job reproduces locally.
- A plan that `plan_guard.sh` refuses is a stop sign: read why before using any
  `ALLOW_*` override.
- `implementation/progress.md` explains why things are the way they are; search it
  before changing a design decision.
- Plan B if the cloud slips: the report states the goals as "teilweise erreicht"
  with the local evidence and the cloud steps as open points (`PLAN.md`).

### Working with an AI assistant

The plan was executed with Claude Code. To continue that way, start a session in
the repo and point it at this file, `PLAN.state.md` and `PLAN.md`. Keep its rules:
no apply without a reviewed plan and guard exit 0, no secrets in prompts or files,
no claim without evidence.

## Owner-only GitHub actions (owner token)

In a personal repository GitHub allows a few actions only to the owner. For these
the shared env file holds a fine-grained token (`GH_OWNER_TOKEN`, commented out)
limited to this repository (Administration, Secrets, Variables, Environments).
Never type or paste it into a command line: `GH_TOKEN=<token> gh …` lands in your
shell history and, for a moment, in the process list. Read it without echo, use
it, unset it. `export` hands it only to the environment of the `gh` process that
follows (not its arguments).

- **Runner registration code:** above.
- **Fix the branch ruleset (S-22; do this first):** the ruleset `cloud-project`
  has the right rules (PR with 1 approval, required checks "Build & Test" and
  "Lint", no force push or deletion) but an empty branch condition, so it applies
  to nothing. Clemens may have fixed it before leaving, so check first (your own
  account is enough):
  ```sh
  gh api repos/Cl3mi/labyrinth/rules/branches/cloud-project -q '.[].type'
  ```
  If that lists `pull_request` and `required_status_checks`, it's done. Otherwise
  send the whole ruleset back with the branch condition set (a full body, so no rule
  gets lost), then run the check again:
  ```sh
  read -rs GH_TOKEN && export GH_TOKEN && gh api repos/Cl3mi/labyrinth/rulesets/28614580 \
    | python3 -c 'import json,sys; d=json.load(sys.stdin); json.dump({k: d[k] for k in ("name","target","enforcement","bypass_actors","rules")} | {"conditions": {"ref_name": {"include": ["refs/heads/cloud-project"], "exclude": []}}}, sys.stdout)' \
    | gh api -X PUT repos/Cl3mi/labyrinth/rulesets/28614580 --input - -q .conditions; unset GH_TOKEN
  ```
  Then repeat S-22 and record it.
- **Change an environment secret or variable** (`gh` asks for a secret's value
  itself, so it is not in the history either):
  ```sh
  read -rs GH_TOKEN && export GH_TOKEN && gh secret set <NAME> --env <staging|production|ops>; unset GH_TOKEN
  read -rs GH_TOKEN && export GH_TOKEN && gh variable set <NAME> --env <env> --body <value>; unset GH_TOKEN
  ```

Everything else (PRs, reviews, merges, re-running workflows) works with your own
account.

Already done, no owner action needed:
- `DELIVERY_ENABLED=true`: the self-hosted deploy jobs start once the runner is
  registered, and every push to `cloud-project` then deploys staging.
- **No approval step in the workflow before prod:** after staging passes, the same
  run deploys prod, but only once `deploy/envs/prod.json` has `"live": true` (job
  `prod-gate`). That PR (Task 18) switches on the prod deploy and prod's
  monitoring.
- The image on ghcr.io can stay private: the deploy logs in with the job's token.
- The VM host keys live in `infra/known_hosts`, not in a GitHub variable.

## Rules that stay

- Never touch Stage 1's network and IP (`team02-net`, 172.16.20.14) or its parked
  snapshot/template: the plan guard checks every apply. The VM itself is parked
  (PK-01); `stage1_snapshot.sh` reports it as not found until RUNBOOK §13 restores it.
- No secrets in git; the CI secret scan and push protection check it.
- Player names are never stored; logs mask them before they leave the VM.
- Only the ports in `DESIGN.md` §5.3 are open, only from the VPN.
- No `tofu apply` without a plan the team has looked at and `plan_guard.sh` exit 0.
- No result in the report or the slides without an evidence ID.
