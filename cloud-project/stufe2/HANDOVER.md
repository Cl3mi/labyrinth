# Stage 2: how to continue (team handover)

Where things stand, what you need on your laptop, and how to continue the plan
without the person who started it. Read this first, then `PLAN.state.md` (current
position) and `PLAN.md` (the tasks).

## Where we are

| Part | Tasks | Status |
|---|---|---|
| Everything built and tested locally | 0–13 | done, reviewed, CI green |
| Read-only recon of Stage 1 | 14 | done (RC-01 pass: the Stage 1 autoscaler can't take Stage 2 lobby entries) |
| Manual setup (keys, buckets, GitHub) | 15 | done except the backup key pair |
| First apply: network, ops, staging | 16 | plan reviewed (10 creates, guard OK), **not applied** |
| Staging live and proven | 17 | – |
| Prod | 18 | – |
| SLO check, game day, evidence | 19 | – |
| Runbook, data protection record | 20 | – |
| Report (German, 4–8 pages) | 21 | – |
| Presentation and demo | 22 | 17.12. |

All Stage 2 work is on branch `stufe2` ([PR #76](https://github.com/Cl3mi/labyrinth/pull/76)
into `cloud-project`). Nothing new runs in the cloud yet; Stage 1
(`team02-game-01`) is untouched and stays the fallback.

## What to read

| File | What it is |
|---|---|
| `DESIGN.md` | what Stage 2 is and why (architecture, ports, data protection, manual steps in §8) |
| `PLAN.md` | the tasks 0–22 step by step, with test IDs and pass criteria |
| `PLAN.state.md` | the current position and what's next |
| `implementation/IMPLEMENTED.md` | per task: what was built, where it lives and why (start here for the code) |
| `implementation/progress.md` | how Tasks 0–13 were built: review findings, fixes and every decision taken on the team's behalf (R1–R39, each with its cost if wrong) |
| `evidence/INDEX.md` | every test with its pass criterion and measured result |
| `CHANGELOG.md` | what changed where and why |
| `../../infra/README.md`, `../../deploy/README.md` | how to run tofu and the deploy |

## Shared secrets (password-protected Proton Drive)

Never in git, chat or the team doc. The Proton Drive folder holds `team02-shared.env`
(S3 keys, state passphrase, owner token, placeholders for your own CloudStack keys)
and a note with the ntfy topic and the Grafana admin login:

| Item | Needed for |
|---|---|
| S3 access key and secret key of the project (`AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`) | tofu state, restore drill |
| tofu state passphrase (`TF_VAR_state_passphrase`) | any tofu command against the real state |
| ntfy topic | subscribe in the ntfy app (server ntfy.sh) to get alerts |
| Grafana admin user and password | first Grafana login, then create personal accounts |
| age backup private key (`team02-backup.key`, once created) | reading backups (restore drill); never onto a VM or into git |
| `GH_OWNER_TOKEN`: fine-grained GitHub token for owner-only actions | runner registration, environment secrets and variables (see below) |

Not shared, each person has their own:
- **CloudStack API keys:** cloud.dibse.at → your user name → Profile → Generate
  keys (generating new keys invalidates your old ones).
- **SSH key:** your own; put the public half in `infra/team-keys/<user>.pub` (see below).

The DB passwords, deploy keys and the other pipeline secrets exist only as GitHub
environment secrets; nobody needs them by hand.

## Laptop setup

1. VPN: NetBird connected (`netbird up`).
2. Tools: `docker`, `tofu` (OpenTofu), `aws` (AWS CLI), `age`, `gh`, `cmk`
   (CloudMonkey binary from github.com/apache/cloudstack-cloudmonkey/releases into
   `~/.local/bin/cmk`). The test scripts fall back to pinned containers for most
   tools, but tofu, aws and cmk are used directly against the cloud.
3. A local env file outside the repo, mode 600: copy `team02-shared.env` from the
   Proton Drive to `~/.config/team02/env` and fill in your own CloudStack keys. It
   looks like this:
   ```sh
   export CLOUDSTACK_API_URL=https://cloud.dibse.at/client/api
   export CLOUDSTACK_API_KEY='<your API key>'
   export CLOUDSTACK_SECRET_KEY='<your secret key>'
   export AWS_ACCESS_KEY_ID='<from Proton Drive>'
   export AWS_SECRET_ACCESS_KEY='<from Proton Drive>'
   export TF_VAR_state_passphrase='<from Proton Drive>'
   ```
   Single quotes matter: unquoted special characters break the file.
4. `cmk set url "$CLOUDSTACK_API_URL"; cmk set apikey ...; cmk set secretkey ...`,
   then `cmk list projects` shows `team02`.
5. Check: `tests/check.sh unit` passes (about 1–2 min), and with the env file
   loaded `cmk list projects` shows `team02` (if not, you are not a member of the
   CloudStack project yet).

## Your SSH key on the VMs

**Before the first apply (Task 16), every team member's key must be in
`infra/team-keys/`.** Right now `clemens.pub`, `brackettz.pub` and `chrispl01.pub` are there (the
latter two taken from their public GitHub keys on 09.12.; if you use another key,
replace your file). Everyone else: add yours before the first apply, or a
teammate with access adds you later with `team_users.sh`.

Add `infra/team-keys/<user>.pub` (lower-case user name, not root/deploy/runner/ubuntu)
in a pull request. After that, team keys don't rebuild VMs:
- VMs created after the merge get every key from cloud-init;
- running VMs get new or removed keys with `infra/scripts/team_users.sh <vm>...`, run
  by any team member who already has access (see `infra/team-keys/README.md`).
  The order: **adding** someone, sync from the pull request's branch before
  merging, then merge; **removing** someone, merge, sync right after, then re-run
  the delivery (the deploy's host audit compares `AllowUsers` with
  `infra/team-keys/`).

For everyday SSH to the VMs (through ops, host keys checked against
`infra/known_hosts`), use the `~/.ssh/config` snippet in `infra/README.md`
("SSH from your laptop").

## How to continue the plan

Work in small pull requests into `cloud-project` once PR #76 is merged (the branch
ruleset requires a PR and green CI). Each task in `PLAN.md` lists its steps, test IDs
and evidence files; record results in `evidence/` and `evidence/INDEX.md`, and
changes in `CHANGELOG.md`.

- **Task 16 (first apply):** follow `PLAN.md` Task 16 and `infra/README.md`:
  `stage1_snapshot.sh before` → `tofu plan -var enable_prod=false -out p1` →
  `plan_guard.sh p1` (must exit 0) → review the plan together → `tofu apply p1` →
  `tofu plan` shows no changes → `stage1_snapshot.sh after` identical. Then commit the
  public IP into `deploy/envs/{staging,prod}.json`, collect the VM host keys with
  `infra/scripts/collect_host_keys.sh --ops-fingerprint SHA256:…` and commit
  `infra/known_hosts`. The fingerprint: open the VM console in the CloudStack UI
  (Compute → Instances → `team02-ops` → View console) and read the ED25519 line
  above the login prompt.
  Then register the runner (Task 16 Step 4), as your team user on ops:
  ```sh
  ssh <you>@<s2-ip>
  read -rs RUNNER_TOKEN          # paste the registration token (see below), Enter
  sudo -u runner bash -c 'cd /opt/actions-runner && ./config.sh --unattended --url https://github.com/Cl3mi/labyrinth --token "$0" --labels team02,ops --name team02-ops' "$RUNNER_TOKEN"
  unset RUNNER_TOKEN
  sudo bash -c 'cd /opt/actions-runner && ./svc.sh install runner && ./svc.sh start'
  ```
  `/opt/actions-runner` is where cloud-init installed the runner, owned by the user
  `runner`; `config.sh` refuses root and works in its own directory, `svc.sh` needs
  root and that directory, and installs a service that runs as `runner`.
  `read -rs` keeps the registration token out of your shell history; while
  `config.sh` runs, the token is briefly visible in the process list and sudo's log
  on ops. That is acceptable: it works once and expires after one hour.
- **Deploy jobs before the runner exists:** every push to `cloud-project` that
  touches the server or `deploy/` starts the delivery, and its self-hosted jobs
  wait in the queue until the runner is registered; GitHub cancels a job after
  24 h of waiting. A deploy also needs the host keys in `infra/known_hosts`; a run
  that started before that commit fails at the first SSH connection. So once the
  runner is registered and `known_hosts` is committed, re-run the delivery and the
  ops workflow once (Actions → workflow → Run workflow on `cloud-project`).
- **Task 17–19:** staging deploy through the pipeline, real-client game, restore
  drill, fault tests on staging, then prod and the game day.
- **Task 20–22:** runbook, data protection record, report, presentation; the
  evidence index and the changelog hold most of the material.

### Order and who can work in parallel

1. **Now, everyone:** review PR #76 (code and these docs), add your key to
   `infra/team-keys/`, then merge.
2. **One person:** create the backup key pair (`age-keygen -o team02-backup.key`),
   put the whole file into the Proton Drive, commit only the `# public key: age1…`
   line as `deploy/db/backup/age.pub` (prod refuses to deploy without it).
3. **One person with the env file and VPN:** Task 16 (apply, host keys, runner with
   the token). Only one person runs tofu at a time (the state is locked while a
   command runs).
4. **Then in parallel:** Task 17 (staging proof; needs the real client and a phone
   for the alert test), report and presentation drafts (Tasks 21–22), runbook
   (Task 20).
5. **After staging is proven:** Task 18 (prod, second apply with
   `-var enable_prod=true`), Task 19 (game day), final evidence.

### If something fails

- `tests/check.sh <level>` collects logs into `tests/out/<run>/`; the same command
  runs in CI, so a red CI job reproduces locally.
- A plan that `plan_guard.sh` refuses is a stop sign: read why before using any
  `ALLOW_*` override.
- `implementation/progress.md` explains why things are the way they are; search it
  before changing a design decision.

### Working with an AI assistant

The plan was executed with Claude Code. To continue that way, start a session in
the repo and point it at this file, `PLAN.state.md` and `PLAN.md`. Keep its rules:
no apply without a reviewed plan and guard exit 0, no secrets in prompts or files.

## Owner-only GitHub actions (use the token from the Proton Drive)

Clemens is not available until the hand-in. In a personal repository, GitHub allows
a few actions only for the owner. For these, the Proton Drive holds a fine-grained
token (`GH_OWNER_TOKEN`) limited to this repository, valid until the hand-in. Use it
only for these actions, and never type or paste it into a command line:
`GH_TOKEN=<token> gh …` would put it into your shell history file (where it stays
after the session) and, for a moment, into the process list. Read it without echo
into a variable instead, use it, and unset it:

- **Runner registration token** (Task 16 Step 4), valid for one hour:
  ```sh
  read -rs GH_TOKEN && export GH_TOKEN && gh api -X POST repos/Cl3mi/labyrinth/actions/runners/registration-token -q .token; unset GH_TOKEN
  ```
  (paste the owner token at the silent prompt, Enter; the registration token is
  printed, paste it into the `read -rs RUNNER_TOKEN` prompt on ops.)
- **Change an environment secret or variable** (only if one has to change; `gh`
  asks for the secret's value itself, so it is not in the history either):
  ```sh
  read -rs GH_TOKEN && export GH_TOKEN && gh secret set <NAME> --env <staging|production|ops>; unset GH_TOKEN
  read -rs GH_TOKEN && export GH_TOKEN && gh variable set <NAME> --env <env> --body <value>; unset GH_TOKEN
  ```
  `export` only puts it into the environment of the `gh` process that follows (not
  into its argv); `unset` removes it from the shell right after.

Everything else (pull requests, merges, re-running workflows) works with your own
GitHub account (all of you have write access).

Already done, so no owner action is needed for it:
- `DELIVERY_ENABLED=true` is set. The self-hosted deploy jobs start as soon as the
  runner is registered (until then they queue, and are cancelled after 24 h), and
  every push to `cloud-project` then deploys to staging.
  **Production has no approval step:** after staging passes, the same run deploys to
  prod, but only once `deploy/envs/prod.json` has `"live": true` (job
  `prod-gate`). That commit, after the prod VMs exist and together with prod's
  public IP, `age.pub` and the prod host keys, is the switch for the prod deploy and
  for prod's monitoring (PLAN Task 18).
- The image on ghcr.io can stay private: the deploy logs in with the job's token.
- The VM host keys live in `infra/known_hosts` in the repo, not in a GitHub variable.

## Rules that stay

- Never touch Stage 1 (`team02-game-01`, 172.16.20.14): the plan guard and the
  Stage 1 snapshot around every apply prove it.
- No secrets in git; the CI secret scan and push protection check it.
- Player names are never stored; logs mask them before they leave the VM.
- Only the ports in `DESIGN.md` §5.3 are open, only from the VPN.
- No `tofu apply` without a plan the team has looked at and `plan_guard.sh` exit 0.
