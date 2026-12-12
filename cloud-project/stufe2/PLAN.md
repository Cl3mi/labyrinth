# Stufe 2 Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking. Milestone markers follow `context-management:milestone-checkpoints` (state file: `cloud-project/stufe2/PLAN.state.md`; team handover: `cloud-project/stufe2/HANDOVER.md`).

**Goal:** Turn the Stage 1 single-VM game server into a system that is:
- containerized and provisioned by IaC;
- monitored;
- delivered from staging to prod with a backed-up Postgres;
- built in its own network next to the untouched Stage 1 VM;

and prove every assignment goal with evidence that could have failed.

**Architecture:** OpenTofu creates an own network `team02-s2` (10.1.2.0/24) with
its public IP and four VMs (ops, app-staging, db-prod, app-prod); cloud-init only
prepares the hosts. A GitHub self-hosted runner on ops deploys images by digest and
Docker Compose stacks over internal SSH, runs DB migrations as a separate job and
rolls game containers out with drain. Traefik (HTTP routers, host network) sits in
front of the game containers with per-IP limits. Prometheus, Grafana, Loki and
Alertmanager on ops alert to ntfy.sh.

**Tech Stack:**
- Infrastructure: OpenTofu ≥ 1.8 + `cloudstack/cloudstack` provider (pinned),
  cloud-init, Docker Engine ≥ 25 + Compose v2.
- Runtime: Traefik v3, Postgres 17, Flyway CLI (`flyway/flyway`), age, AWS CLI
  (`amazon/aws-cli` image).
- Observability: Prometheus, Alertmanager, Grafana, Loki, Grafana Alloy,
  blackbox-exporter.
- Testing: k6 ≥ 1.0, QEMU + `cloud-localds`, RustFS (local test only).
- Delivery and security: GitHub Actions + GHCR, Trivy, gitleaks, CodeQL.
- Python 3 (standard library only) for the fake lobby, lobby library, autoscaler,
  rollout, `render_env`, lobby-exporter and smoke client.

**Spec:** `cloud-project/stufe2/DESIGN.md` (decision IDs D1–D15; review findings in
`REVIEW.md`, mapped in DESIGN §12). All three were local only until 03.12.; since
then they are committed for the team review and the handover (`HANDOVER.md`).

## Global Constraints

**Stage 1 protection**
- Never modify `team02-game-01` (id `4914418f-8c82-4fd2-9dd6-75abaec33c9e`), its
  network `team02-net` (`deae537a-4da7-49d3-aaa3-6abf01912b96`), its IP
  `172.16.20.14` (`746aa0a9-7f65-4cf2-b0f8-b64795d08fc6`) or its rules.
- No file under `infra/` contains any of these IDs (CI check `stage1-id-check`).
- Every apply runs `plan_guard.sh` and the Stage 1 snapshot before and after
  (I-05).
- No Stage 2 instance registers in the real lobby before RC-01 (Task 14) has
  passed. Until then only the fake lobby is used.

**Platform values**
- **Project:** `cd9db827-32a4-4680-a337-da9002ed7888`.
- **Zone:** `15f6f0a7-389e-4ee7-b4fd-5036429aac48`.
- **Template:** Ubuntu 24.04 `f512a94a-337b-4e5f-a19a-14ddf7ad28da`.
- **Network:** `team02-s2`, 10.1.2.0/24, gateway 10.1.2.1, offering
  `isolated-internet`, its own source-NAT IP (`<s2-ip>`, tofu output `public_ip`,
  committed to `deploy/envs/*.json`).
- **Fixed internal IPs:** ops `10.1.2.10`, app-prod `10.1.2.20`, db-prod
  `10.1.2.21`, app-staging `10.1.2.30`.
- **Offerings:** app-prod `s2.2c4g`, db-prod `s2.1c1g`, app-staging `s2.1c1g`, ops
  `s2.2c2g`. Final only after M-00 and B-04.
- **Data volumes:** db-prod 10 GB, app-staging 10 GB, ops 20 GB.
- **Instances:** `expunge = true`; replacements are destroy-then-create.
- **Public ports on `<s2-ip>`**, firewall source `10.98.0.0/16` only:

  | Port(s) | Target |
  |---|---|
  | 9082–9091 | app-prod (prod games) |
  | 9182 | app-staging (staging game) |
  | 22 | ops:22 (bastion) |
  | 3000 | ops:3000 (Grafana) |

  Firewall and port-forward resources use `managed = true`. The IP belongs to Stage
  2 only, so a rule clicked by hand is removed at the next apply.
- **Host ufw rules:** DESIGN §5.3 table.

**App values**
- **Game container N, identity and lobby:**
  - `SERVER_PORT` = public port; `SERVER_PUBLICHOST=<s2-ip>`.
  - `SERVER_NAME` = `Team02 Prod #N` / `Team02 Staging #N` / `Team02 Local #N`.
  - `LABYRINTH_INSTANCE_ID` = `prod-N` / `staging-N` / `local-N`.
  - `MANAGEMENT_API_URL` = `https://mgmt.dvl.spalx.dev` (fake lobby locally and in
    CI).
- **Game container N, database:**
  - `SPRING_DATASOURCE_URL`, user `labyrinth_app`, `SPRING_FLYWAY_ENABLED=false`.
  - `SPRING_DATASOURCE_HIKARI_MAXIMUM_POOL_SIZE=2`,
    `SPRING_DATASOURCE_HIKARI_CONNECTIONTIMEOUT=3000`.
- **Game container N, runtime:**
  - `MANAGEMENT_SERVER_PORT=8081` (never published).
  - `LOGGING_LEVEL_LABYRINTH_SERVER=WARN` (`INFO` locally).
  - `SERVER_TOMCAT_MAX_CONNECTIONS=32`, `SERVER_TOMCAT_ACCEPT_COUNT=10`,
    `SERVER_TOMCAT_THREADS_MAX=20`.
  - `JAVA_TOOL_OPTIONS=-Xmx192m -XX:+UseSerialGC -XX:ReservedCodeCacheSize=32m
    -XX:MaxMetaspaceSize=16m -XX:+ExitOnOutOfMemoryError
    -Dsun.net.client.defaultConnectTimeout=2000
    -Dsun.net.client.defaultReadTimeout=3000`. The last two bound every lobby call;
    the lobby client is `RestTemplate` on `HttpURLConnection` without timeouts
    (DESIGN §3.1). **Task 4 result (29.11.):** CDS archive kept (`-Xshare:on
    -XX:SharedArchiveFile=/app/app.jsa`, −50 % start) and `-XX:TieredStopAtLevel=1`
    kept (−53 % start, AI turn not slower; P-00 check in Task 11). The 16m metaspace
    (10.4 MiB × 1.5) assumes CDS + C1; without C1 it becomes ≈ 22m (re-run
    `memory.sh`). The image defaults `MANAGEMENT_API_URL` to the dead
    `http://127.0.0.1:9`.
  - Limits: `mem_limit 300m`, `cpus 0.5` (**provisional**: ST-00 median 5.4 s on an
    idle host; F-01 under load confirmed it, median routable 7.6 s; final check:
    idle cold start on staging, Task 17 Step 4),
    `pids_limit 256`. M-00 peak 158.8 MiB.
- **Game container healthcheck:** `/actuator/health/liveness`, `interval 5s`,
  `timeout 2s`, `start_period 60s`, `start_interval 1s`, `retries 3`.
  `stop_grace_period 30s`.
- **Image:** `ghcr.io/cl3mi/labyrinth-server`, always deployed **by digest**. All
  other images are pinned to tag + digest, all GitHub Actions to a commit SHA.
- **Traefik:** start values, final after S-19, F-09 and S-03:
  - HTTP routers, `PathPrefix(`/game`)`;
  - `inFlightReq` 5 per source IP per router (one game + one overlapping reconnect);
  - `rateLimit` average 5/s, burst 10 per source IP;
  - both with `sourceCriterion.ipStrategy.depth: 0`;
  - access log with `ClientHost`, `ClientAddr` and headers dropped;
  - metrics entry point `<vm-ip>:8899`.
- **Autoscaler:**
  - Prod: `MIN_FREE=2`, `MIN_RUNNING=2`, `MAX_INSTANCES=10`.
  - Staging: `MIN_FREE=1`, `MIN_RUNNING=1`, `MAX_INSTANCES=1`.
  - Both: `IDLE_BEFORE_STOP=300` s, `UNHEALTHY_BEFORE_RESTART=30` s (a paused container counts as unhealthy), runs every
    30 s.
  - Stops only with 0 open connections; restarts unhealthy containers.
- **Rollout:** drain `max_wait=600` s; `--no-drain` in batches of 2.
- **Backups:**
  - daily 03:00 Europe/Vienna: `maintenance.sql` first, then the dump;
  - `pg_dump -Fc --exclude-table-data=game_snapshot | age -r <pubkey>` → `s3://team02-backups/<env>/YYYY-MM-DDTHHMMZ.dump.age`;
  - bucket default retention COMPLIANCE 14 days;
  - weekly prune of versions older than 14 days by version ID;
  - volume snapshots daily 03:30, keep 7.
- **Retention:**
  - results (`game` + `player_result`): 90 days after `ended_at`;
  - `IN_GAME` games whose snapshot (or, without one, whose start) is older than 24 h
    become `ABORTED` and lose their snapshot;
  - Loki 7 d, ingestion 1 MB/s per tenant (burst 2 MB), 256 KB/s per stream;
  - Prometheus 15 d or 6 GB;
  - Docker `json-file` `max-size=10m`, `max-file=3`, `tag={{.Name}}`.

**Security baseline (applies to every task)**
- **Secrets:** only GitHub **environment** secrets (`staging`, `production`, `ops`;
  names in DESIGN §8 M4), no repository secrets. Nothing secret in the repo, User
  Data, tofu state, logs, CI output or evidence files. The age private key never
  leaves team laptops and the team's own private channel for it (`HANDOVER.md`,
  "Shared secrets").
- **Networking:**
  - no container publishes a port on a non-loopback address;
  - services reachable from the network use `network_mode: host`, so ufw is the
    only host firewall;
  - `compose_audit.py` enforces both.
- **Containers:**
  - non-root, `read_only: true` + `tmpfs: /tmp` where the service allows it;
  - `cap_drop: [ALL]`, `security_opt: [no-new-privileges:true]`, never
    `privileged`;
  - the Docker socket is mounted into no container except cAdvisor (read-only);
  - Alloy reads log files read-only;
  - the autoscaler runs on the host.
- **Hosts:**
  - SSH key-only, `PermitRootLogin no`, `AllowUsers` = team users + `deploy`
    (+ `runner` on ops); team users on running VMs synced by
    `infra/scripts/team_users.sh`, host keys committed in `infra/known_hosts`;
  - unattended-upgrades;
  - ufw default deny inbound;
  - deploy keys restricted with
    `from="10.1.2.10",no-agent-forwarding,no-port-forwarding,no-pty`.
- **Runner:**
  - self-hosted jobs only on `push` to `cloud-project` and `workflow_dispatch`,
    never `pull_request`/`pull_request_target`;
  - fork-PR approval for all outside collaborators;
  - the runner user has no Docker group and no sudo, and deploys ops like every
    other VM.
- **`GITHUB_TOKEN`:** least privilege per job (`contents: read` default;
  `packages: write`, `security-events: write` only where needed).
- **Game code:** the protocol and game logic stay unchanged. The only Java changes
  are Task 1 and Task 2.

**Repo and planning docs**
- `DESIGN.md`, `PLAN.md`, `PLAN.state.md`, `REVIEW.md` and `REVIEW-BRIEF.md` in
  `cloud-project/stufe2/` were local only from 28.11. to 03.12.; since 03.12. they are
  committed (with `implementation/` and `HANDOVER.md`) so the team can review and
  continue the plan. They never hold secrets; the CI secret scan checks them too.
- *(rev. 09.12.)* Citing DESIGN sections and decision IDs (D1–D15) in committed
  documents is fine now that the planning docs are in the repo. Each document
  still states the reasons its reader needs; the report explains every decision
  in its own words (a D-number alone is not a reason). Code comments keep their
  own explanations.
- **Branch model (decision 29.11.):** Tasks 0–13 are built on the branch `stufe2`
  (from `cloud-project` at `a3c9c19`), one reviewed commit per task. When Task 13 is
  done and the repo owner agrees (done 02.12.), `stufe2` is pushed and opened as a PR into
  `cloud-project`; CI runs on the PR, the team reviews it, then it is merged. Tasks
  14–22 run from `cloud-project`, because self-hosted deploy jobs only run on pushes
  to `cloud-project` (Security baseline → Runner). From Task 13 on, a push to
  `cloud-project` also starts `delivery.yml`.
- **Team doc:** "Labyrinth Stage 2: implementation notes"
  (https://claude.ai/artifact/6p9gjhzUCR2JUyfWJXdJ8v) says what was implemented,
  where and why, for the team. It is updated after each task and never cites these
  planning docs.
- A git worktree does not contain the planning docs: executors read them at
  `/home/clemi/labyrinth/cloud-project/stufe2/`, and `PLAN.state.md` is kept there.

**Process**
- **Local tools:** Docker and Python 3 are installed natively. Maven runs on JDK 25
  (a newer JDK breaks Lombok, DESIGN §3.1): natively if `java -version` reports 25,
  otherwise in `maven:3.9-eclipse-temurin-25`. Every other tool runs through
  `tests/lib/tools.sh`: the local binary if there is one,
  otherwise its pinned official image via `docker run --rm` with the repo mounted.
  That covers `tofu` ≥ 1.8, `k6` ≥ 1.0, `actionlint`, `shellcheck`, `hadolint`,
  `yamllint`, `gitleaks`, `trivy`, `promtool`/`amtool` and the AWS CLI, so laptop,
  CI and teammates run the same versions. Native installs only: `cmk` (Phase 1),
  `age` (Task 7), `qemu-system-x86_64` + `cloud-localds` (Task 12).
- **SSH budget:**
  - Stage 1: Task 14 only (read-only, one multiplexed connection);
  - ops: Task 16 (runner registration);
  - Task 17 drills from a laptop through ops (team user, `infra/README.md` SSH
    config): backup trigger, fingerprints, restore, crash and hang tests
    (*rev. 09.12.:* no workflow does these on staging; `RUNBOOK.md` §8);
  - team user syncs with `team_users.sh`.
  - Deploys and their checks go through the runner.
- **Changelog:** every cloud-side change gets a line in
  `cloud-project/stufe2/CHANGELOG.md` (date, what, why, command).
- **Evidence:** every verification writes an evidence file (Test & Evidence
  Strategy). A goal counts as "erreicht" in the report only with an evidence file
  behind it.
- **Language:** the report is German; repo docs may be English.
- **Build loop:** every task's last step before its commit runs `tests/check.sh` at
  the level that Test & Evidence Strategy → Build loop names for it → PASS. A red
  check is never committed. A task's new tests join their level in the same commit.
- **Execution (decision 29.11.):** subagent-driven, one implementer and one reviewer
  per task, in the order 0–9, 11, 10, 12, 13 (Task 10 uses `game.js` from Task 11).
  `./mvnw` in a step means `mvn25`. Steps that need a person (real client, phone)
  are listed in the task report and done with the team in one session; the task
  still completes.

## Schedule and owners

*(rev. 09.12.: replaces the schedule of 28.11., whose dates have passed.)* Tasks 0–15
are done (Task 15 except the backup key pair). People are **suggestions by role;
the team confirms them** (roster and roles: `HANDOVER.md` → "Team"). Thomas = Thomas
Klammer, Chris = Chris Plattner, Fabian = Fabian Egger, Miralem = Miralem
Djedovic, Romed = Romed Kelmer; Clemens is absent until the hand-in.

| Day | Cloud and code (apply operator, backup key holder, reviewers) | Report, docs, presentation |
|---|---|---|
| Wed 09.12. | review PR #76, Thomas confirms the player-name gate (Task 1 Step 0), approve, merge; fix the ruleset (owner token, S-22); key PRs (Fabian, Miralem, Romed); age key pair + `age.pub` PR (backup key holder) | report skeleton read by everyone, roles confirmed |
| Thu 10.12. | Task 16: apply #1 (apply operator, e.g. Chris or Thomas), `public_ip` + `known_hosts` PR, runner, ops deploy, S-20 | report ch. 2 and 3 from local evidence (`IMPLEMENTED.md`, DESIGN) |
| Fri 11.12. | Task 17: staging deploy (C-02), restore drill (R-02/R-03), crash test + phone alert (F-11, O-01), cold start, rollback (D-01), scans, S-03 with two laptops | start RUNBOOK + DATENSCHUTZ final versions from the drafts |
| Sat 12.12. | Task 18: apply #2, `live: true` PR, prod deploy (C-03), G-01/G-02; A-01 starts; P-01 load test; K-01 | full report draft |
| Sun 13.12. | R-05 (first nightly prod backup), A-01 read at 20:00 | QM review: every claim has an evidence ID; final report |
| Mon 14.12. | – | **submit the report** |
| Tue 15.12. – Wed 16.12. | short game day (GD-01/PM-01) if prod runs; record fallback clips | deck, DEMO.md, rehearsal Wed 16.12. |
| Thu 17.12. | – | **presentation** |

**Plan B if the cloud slips:** keep the dates for the report and the presentation.
The report states each goal as "teilweise erreicht" with its local evidence and
lists the cloud steps that did not run as open points (chapter 5). Never claim a
result without evidence; a failed or skipped cloud check is reported as such.

**Cut list,** first to last: `tofu test` mocks (keep `plan_guard.sh` + I-05) → QEMU
boot tests (keep `cloud-init schema` + B-04 run once; `tests/check.sh boot` is
recommended before an apply that changes cloud-init or embedded files, not
required for docs-only changes) → R-06 snapshot restore → P-04 → teammate
reproduction beyond restore and kill → 3 runs for the reboot test → game day
(GD-01) if prod is live too late.

**Never cut:** restore drill, kill test with phone alert, pipeline with gate
(reviewed PR + `live`), Trivy, gitleaks, API rule check + scans, SLO load test,
G-01, DATENSCHUTZ, RUNBOOK, report, rehearsal.

## Test & Evidence Strategy

**Build loop: one command, always green.** `tests/check.sh [LEVEL] [--only]` runs
LEVEL and every level above it in the table (`--only`: just that one). Without
LEVEL it runs the highest chained level that exists.

| Level | From task | Checks | Budget |
|---|---|---|---|
| `unit` | 0 | install Contracts + ManagementClient, `Labyrinth.Server` Maven tests with a dead lobby URL; every `test_*.py`; from Task 9 `promtool test rules`; from Task 12 `tofu fmt -check`, `validate`, `test`, guard fixtures | 4 min |
| `image` | 4 | build the image; container + fake lobby + throwaway Postgres (Flyway in the app); `protocol_smoke.py` lobby scenario and `--game`; DB: snapshot row while the game runs, `FINISHED` and one `player_result` row per player after it, no `username` column | 5 min |
| `stack` | 6, 7, 8 | local compose stack (Traefik, 2 game containers, fake lobby): smoke and `--game` through Traefik on `game1` and `game2`; the fake lobby lists `Team02 Local #1/#2` with the right URIs; limit + 1 connections from one address → the extra one refused. From Task 7: db stack, migration job, roles, maintenance (R-07), backup → restore round trip with dump scope (R-08), DB assertions after `--game`. From Task 8: `test_redaction.sh` | 8 min |
| `full` | 9, 11 | agents and ops on top: every Prometheus target up; WebSocket probe gets 101; a test alert reaches a local webhook sink; Loki has this run's game logs and no test player name. From Task 11: `game.js GAMES=1` for 60 s within thresholds | 10 min |
| `faults` | 10 | `tests/faults/*.sh` (F-01 … F-12) | 60 min |
| `boot` | 12 | QEMU boot tests B-01 … B-04; outside the chain, run before every apply | 20 min |
| `remote <env>` | 13 | smoke, lobby entry, probe against staging or prod, plus `--game` on staging only; the pipeline's verify jobs call it; `--public` runs the subset a laptop with VPN can reach | 3 min |

Rules:
- Task 0 proves the loop on the untouched code: green baseline, and a planted failure
  turns it red.
- A task adds its tests to its level in the same commit. Level files are
  `tests/levels/<level>.sh`, one function per check.
- Output: one line per check, `PASS|FAIL <name> <seconds>s`; the full log goes to
  `tests/out/<RUN_ID>/check.log` (`tests/out/` is already git-ignored by `**/out/`).
- On a failure `check.sh` runs `tests/debug/collect.sh tests/out/<RUN_ID>` and prints
  the folder. It collects whatever exists and skips the rest: `docker ps -a`, each
  container's state, health log and last 300 log lines, fake lobby `GET /servers`, DB
  row counts and the last 5 games, Traefik routers, Prometheus targets and firing
  alerts. Never env files or `Config.Env`.
- Every assertion message names the expected and the actual value.
- `RUN_ID` (UTC timestamp) is part of every test player's name (`smoke-<RUN_ID>-1`),
  so one grep finds a run's log lines. Locally the server logs at INFO.
- Checks run one after another and close their connections. Locally every connection
  reaches Traefik from the same address (the Docker bridge gateway), so the per-IP
  limit counts all local tests together.
- Over budget is a finding: note it in CHANGELOG and make the check faster before
  adding more.
- CI runs the same commands (`unit`, `image --only`), so a red CI run is reproduced
  locally with the command from its log.

**Layers** (all automated ones run in CI on every push to `cloud-project`):

| Layer | What | Tool | Where |
|---|---|---|---|
| Unit | fake lobby, lobby lib, autoscaler, rollout, `render_env`, lobby-exporter | `python3 -m unittest discover` | CI |
| Unit (infra) | plan shape: ports, CIDRs, `prevent_destroy`, no secret-looking strings in `user_data`, no Stage 1 IDs | `tofu test` (`mock_provider "cloudstack"`), `stage1-id-check` | CI |
| Unit (plan guard) | guard exit codes on fixture plans | `plan_guard.sh` + fixtures | CI |
| Unit (alerts) | each alert fires and stays silent | `promtool test rules` | CI |
| Static | Dockerfile, shell, YAML, workflows, compose, HCL, secrets | hadolint, shellcheck, yamllint, actionlint, `docker compose config` + `compose_audit.py`, `tofu validate`, gitleaks | CI |
| Security | image + deps CRITICAL fail, HIGH report; code | Trivy, CodeQL, Dependabot | CI |
| Integration | server against real Postgres (existing Testcontainers tests); V1→V2→V3 with data; role split | Maven + Testcontainers, `tests/db/test_roles.sh` | CI |
| Contract | the built image speaks the shared protocol and registers with the (fake) lobby | `protocol_smoke.py` against the container + fake lobby + Postgres | CI |
| Boot | rendered cloud-init boots Ubuntu 24.04 locally; host assertions; staging in 1 GB; no data disk | QEMU + `cloud-localds` + `tests/boot/` | local, before any apply |
| End-to-end + faults | whole stack on a laptop, real client, F-01…F-12 | Compose + `tests/faults/` | local; selected ones on staging |
| Load / abuse | SLO load, stress, flood, malformed | k6 from laptops | local, staging, prod window |
| Security verification | API rule set, scans, DB L4/L7, host audit, Object Lock, GitHub settings | `cmk`, nmap, `host_audit.sh`, AWS CLI, `gh api` | staging + prod |
| Drills | restore from a laptop, rollback, VM replacement, game day | manual, timed | staging, prod |

**Evidence protocol.** Every non-unit verification writes
`cloud-project/stufe2/evidence/<YYYY-MM-DD>_<test-id>.{txt,json,png}` containing:
- the command(s);
- UTC start and end;
- environment, git SHA and image digest;
- the conditions (CPU and memory limits, instance count, load source and path);
- raw output;
- pass or fail against the target.

Rules:
- **Pass criteria fixed in advance.** The criterion and the **negative control**
  (the deliberate fault the check must detect) are written into `evidence/INDEX.md`
  before the run. Each INDEX entry copies its catalogue row (goal, check, pass,
  negative control), so INDEX reads on its own. Negative controls run at
  least once.
- **Failed runs stay** and appear in the report.
- **3 runs for SLO measurements**; the report states all three and the median.
- **Teammate reproduction:** a teammate reproduces the restore drill and the kill
  test, marked in INDEX.
- **Scrubbing:** evidence files are checked with gitleaks and for `10\.98\.\d+\.\d+`
  and player names before commit.

**Test catalogue** (seed of `evidence/INDEX.md`, which becomes report chapter 4):

| ID | Goal | Check | Pass | Negative control | Task |
|---|---|---|---|---|---|
| ST-00 | 2 | Container start → healthy → routable via Traefik | median < 12 s at planned CPU limit | `cpus 0.25` run shows it fails | 4, 6 |
| M-00 | 11 | Peak RSS per game container idle / in game | `10 × peak + 600 MB ≤ 3.6 GB` | – (measurement) | 4 |
| M-01 | 11 | 10 containers in game, `docker stats` | as M-00 | – | 10 |
| E2E-01 | 7 | Local game to `GAME_OVER` with the real client (fake lobby) | result row, no `username` column | – | 10 |
| F-01 | 4 | Kill a game container mid-game | routable < 12 s, client reconnects without dialog (client backoff: attempt 4–5), same game, 3 runs | `restart: "no"`: never routable | 10 |
| F-02 | 4 | DB down mid-game | game continues; alert; next game recorded after recovery | – | 10 |
| F-03 | 4 | DB down at container start | container healthy < 15 s (Hikari timeout 3 s), no restart loop; persistence resumes | `SPRING_FLYWAY_ENABLED=true`: crash loop | 10 |
| F-04 | 9 | Lobby unreachable | games continue; autoscaler idle; `labyrinth_lobby_up 0` | – | 10 |
| F-04b | 4 | Lobby hangs (accepts, never answers) during a game | turn timer and 30 s AI takeover still work | without the `sun.net` timeouts the turn timer never fires | 10 |
| F-05 | 5 | 1000 malformed msgs/s for 5 min | other games p95 < 200 ms; ops data growth < 200 MB; no scrape gap; `LogsDropped` fires (Alloy rate-limit drops) | Alloy limits off: growth unbounded | 10 |
| F-06 | 4 | Snapshot older than max age | game aborted cleanly, server healthy | – | 10 |
| F-07 | 5 | Spoofed idle and duplicate lobby entries for an in-game instance | autoscaler and rollout don't touch it; `LobbySpoofing` fires | open-connections check off: instance stopped | 10 |
| F-08 | 4 | Hung container (`docker pause` and SIGSTOP) | restarted < 90 s; `ContainerUnhealthy` fires | – | 10 |
| F-09 | 2 | Idle client 5 min in lobby and in game via Traefik | still connected | – (the run decides the `readTimeout` value) | 6 |
| F-10 | 4 | VM boot without data disk | docker/Postgres not started | with disk: started | 12 |
| F-11 | 9 | Kill test on staging: JVM crash (`kill -SEGV 1` in game-1; `docker kill` is a manual stop) + phone alert from O-01 (a crash healing in < 12 s is shorter than `GameInstanceDown`'s 1 min) | routable < 12 s + ntfy alert on a phone | – | 17 |
| F-12 | 4 | Server restart during the lobby (2 players joined, no game started) | reconnect with the old token → `ACTION_ERROR` `PLAYER_NOT_FOUND`; `CONNECT` with a name → both back in `LOBBY_STATE` | – (pins known behaviour) | 10 |
| F-21..23 | 4 | Reboot app-prod | in lobby < 60 s | – | 19 |
| S-01/S-02 | 5 | Flood 200 conns from one IP; malformed input (invalid JSON, unknown type, 1 MB) | ≤ limit accepted, other ports fine; container stays up | limit off: all accepted | 11 |
| S-03 | 5 | Per-IP limit with real IPs: laptop A opens limit+1 connections, laptop B connects | A's extra refused, B accepted | both share one counter = IPs masked | 17 |
| S-11/S-12 | 5 | S-01/S-02 on staging | as local | – | 17 |
| S-13 | 5 | nmap `<s2-ip>` from VPN | only 22, 3000, 9082–9091, 9182 | – | 17 |
| S-14 | 5 | nmap from ops to each VM | only §5.3 ports | an extra container port: found | 17 |
| S-15 | 5 | Trivy on the deployed digest | 0 CRITICAL | – | 17 |
| S-16 | 5 | DB from app-staging and ops: TCP; login | TCP times out; from app-prod login works | ufw rule removed on staging DB: connect succeeds | 18 |
| S-18 | 4 | Object Lock: delete by version ID, with bypass header | AccessDenied both; plain delete only creates a marker | governance bucket locally: bypass succeeds | 7, 17 |
| S-19 | 5 | Limit semantics: same IP on two entry points | documented per router or global | – | 6 |
| S-20 | 5 | `cmk list firewallrules/portforwardingrules` for `<s2-ip>` | exactly the §5.3 set | – | 16 |
| S-21 | 5 | gitleaks over full history; grep tofu state for secret names | clean | planted fake secret on a branch: found | 20 |
| S-22 | 7 | `gh api`: fork approval, branch rules that apply to `cloud-project`, env branch policies (production without required reviewers, team decision), secret names, no repo secrets | as M4 (rev. 08.12.) | – | 15 |
| G-01 | 6 | Loki search for test player names and `10\.98\.` after a game | 0 hits | same search on raw Docker logs: hits | 10, 18 |
| G-02 | 6 | `\d player_result` | no `username` | – | 18 |
| R-02 | 4 | Backup → download → decrypt → restore into local Postgres | fingerprints equal | corrupted object: restore refuses | 17 |
| R-03 | 4 | Restore drill on staging from a laptop (drop table → restore) | fingerprints equal, < 30 min | – | 17 |
| R-04 | 4 | Snapshot policies via tofu | `cmk list snapshotpolicies` shows both | – | 18 |
| R-05 | 4 | First nightly prod backup | object present, `BackupTooOld` silent | metric older: alert | 18 |
| R-06 | 4 | Restore from a volume snapshot | fingerprints equal | – | 17 (cut list) |
| R-07 | 6 | Nightly cleanup on seeded rows: finished 91 d and 89 d ago, aborted 100 d ago, running with a 25 h old and a 1 min old snapshot | the 91 d and 100 d games are gone with their results; the 89 d game stays; the 25 h game is `ABORTED` without snapshot; the 1 min game is untouched; a second run changes nothing | status filter removed: the running game is deleted | 7 |
| R-08 | 4, 6 | Dump scope and restore of a running game | `pg_restore -l` lists the `game_snapshot` table but no `TABLE DATA` for it; after the restore 0 snapshot rows, and a server started with that game's instance ID marks it `ABORTED` | dump without the exclude: the data entry appears | 7 |
| I-01..I-04 | 8 | plan + guard; drift; VM replacement (data intact, timed); prod plan creates only | as Task | guard fixtures | 16–18 |
| I-05 | 8 | Stage 1 snapshot before and after every apply | diff empty | – | 16–18 |
| B-01..B-03 | 8 | Boot ops / app / db profiles locally | `assert_host.sh` PASS | – | 12 |
| B-04 | 11 | Staging profile in a 1 GB VM, protocol smoke game | ≥ 100 MB available, no OOM | – | 12 |
| C-01..C-03 | 7 | CI green; staging run; prod run after the gate (reviewed merged PR + `live: true`) | green | failing test blocks the run | 13, 17, 18 |
| D-01 | 7 | Rollback to the previous digest | < 5 min from the workflow dispatch | – | 17 |
| D-02 | 10 | A teammate follows RUNBOOK "replace VM" + "rotate DB password" | works from the doc alone | – | 20 |
| D-03 | containers | All game containers incl. stopped on the deployed digest | yes | stop one, deploy without recreate: found | 13, 17 |
| O-01 | 9 | `docker stop game-2` → alert on a phone | received < 2 min | – | 10, 17 |
| O-02 | 9 | Game behind Traefik down, Traefik up | probe fails, `GameInstanceDown` fires | TCP probe would stay green | 10 |
| P-00 | 2 | `game.js GAMES=2` locally | thresholds met | – | 11 |
| P-01..P-03 | 2 | `game.js GAMES=10 PLAYERS=4` on prod from 2 laptops | p95 < 200 ms (median of 3) | – | 19 |
| P-04 | 2 | Stress: raise the message rate until p95 > 200 ms or errors > 1 % | breaking point reported | – | 19 |
| A-01 | SRE | Player-visible availability go-live → 13.12. 20:00 (about 1 day; report the measured window and its length) | ≥ 99.5 % | stop the staging game for 5 min: the staging SLI drops | 19 |
| K-01 | 11 | `quotaSummary` + `quotaStatement` | cost table | – | 19 |
| RC-01 | anti-goal | Stage 1 autoscaler ignores Stage 2 names | confirmed by code line | – | 14 |
| GD-01, PM-01 | SRE | Game day; blameless postmortem | document exists, actions tracked | – | 19 |

## Threat Model (STRIDE-lite, input for D13 and the report)

| Attacker / failure | Asset | Entry | Mitigation | Residual risk |
|---|---|---|---|---|
| Other students on the VPN | game availability | game ports | Traefik per-IP limits, `/game` only, Tomcat caps, container limits, autoscaler cap, alerts | lobby squatting from many IPs; message floods in an open connection (CPU-limited only) |
| Same, using the shared lobby | our automation | lobby API (no auth) | name + URI matching, busiest-wins, open-connections check, `LobbySpoofing` alert | forced scale-up to `MAX_INSTANCES`; deleted entries until the next heartbeat |
| Same | monitoring | malformed-message log flood | log level WARN, Alloy drops stack traces and rate-limits, Loki limits, Prometheus size limit | lost log lines during a flood (alerted) |
| Same | Grafana | :3000 | personal accounts, renamed admin, brute-force protection, anonymous off | login page visible; one account can be locked temporarily |
| Same | SSH | :22 on `<s2-ip>` | key-only, AllowUsers, only ops exposed | – |
| Malicious PR on the public repo | runner → deploy keys → VMs | self-hosted runner | no PR triggers on self-hosted jobs, fork approval, branch ruleset, environment secrets, per-env keys with `from=` | a maintainer approving a malicious fork PR |
| Compromised dependency / base image | prod hosts | image | Trivy gate, Dependabot, pinned digests, deploy by digest | zero-days |
| Leaked S3 key (one per project, endpoint public) | backups, tofu state | s3.cloud.dibse.at | age-encrypted dumps, state encryption, Object Lock COMPLIANCE on backups | read of ciphertext; fill quota; delete tofu state versions |
| Leaked CloudStack API key | all resources | API | personal keys, never in CI or repo, rotation in RUNBOOK | – |
| Compromised game container | DB | 5432 | DB only from app-prod (ufw + pg_hba), DML-only role, read_only + cap_drop | read/modify game rows |
| VM replaced without its data disk | DB data | apply | fail-closed mount + marker, I-03 drill | – |
| Platform outage (single server) | everything | – | documented, excluded from error budget, Stage 1 fallback | no real HA (Stage 3) |

## Review Focus

1. **Lobby data that lies** (spoofed, duplicate or missing entries). The autoscaler
   and rollout never stop or force-restart an instance with open connections →
   Task 5 unit tests, Task 10 F-07.
2. **A restarted game container must be routable before our client gives up**
   (≈ 15.5 s) → Task 4 ST-00, Task 6 healthcheck values, Task 10 F-01.
3. **A VM that boots without its data disk** must not start an empty database →
   Task 12 F-10, Task 17 I-03.
4. **Floods of malformed input or connections from one source** must not degrade
   other games or monitoring → Task 9 Loki limits, Task 10 F-05, Task 11 S-01/S-02.
5. **An apply never changes Stage 1 and never restarts a prod VM implicitly** →
   Task 12 guard fixtures and `stage1-id-check`, I-05 in Tasks 16–18.

---

## Phase 0 – local, no cloud contact, fake lobby only

### Task 0: Build loop and green baseline

**Files:** Create `tests/check.sh`, `tests/lib/common.sh`, `tests/lib/tools.sh`, `tests/levels/unit.sh`, `tests/debug/collect.sh`

**Interfaces:**
- **`tests/check.sh [unit|image|stack|full|faults|boot|remote <env>] [--only]`:**
  levels, output and failure handling as in Test & Evidence Strategy → Build loop.
  Exit 0 only if every check passed. Sources `tests/levels/<level>.sh` for each
  level that exists.
- **`tests/lib/common.sh`:** `RUN_ID`, `OUT_DIR`; `check <name> <function>` runs one
  check, times it, prints the `PASS|FAIL` line and appends the output to
  `check.log`; `expect_eq <what> <expected> <actual>` fails with both values.
- **`tests/lib/tools.sh`:** one shell function per tool from Process → Local tools
  (`tofu`, `k6`, `hadolint`, …). Each uses the local binary if `command -v` finds
  it, otherwise `docker run --rm` of the image pinned in that file by tag + digest.
  The first version has `mvn25` and `shellcheck` (for the test scripts themselves);
  later tasks add their tools.
- **`mvn25 <args…>`:** native `mvn` if `java -version` reports 25, otherwise
  `maven:3.9-eclipse-temurin-25@sha256:93b8a14ea2f412782e4e842651273b4d903e35cc496284f178fbbe2d67d00976`
  (tested 29.11.: 568 tests green in 57 s) with:
  - `--network host` and the Docker socket mounted, so Testcontainers works;
  - `--user $(id -u):$(id -g)` and `--group-add <socket gid>`, so `target/` stays
    owned by the user;
  - `~/.m2` mounted as the local repository;
  - the repo mounted at its own path and used as the working directory;
  - `MANAGEMENT_API_URL` passed through.
- **`tests/levels/unit.sh`:**
  - `mvn25 -B -q -DskipTests install` in `Labyrinth.Contracts`, then in
    `Labyrinth.ManagementClient` (the order CI uses);
  - `MANAGEMENT_API_URL=http://127.0.0.1:9 mvn25 -B -q test` in
    `Labyrinth.Server`. The variable keeps `ApplicationTests` out of the shared
    lobby until Task 2's test config does that permanently;
  - `python3 -m unittest discover -s <dir>` for each directory with `test_*.py`.
- **`tests/debug/collect.sh <dir>`:** as in Build loop; Tasks 4, 6, 7 and 9 extend it.

- [ ] **Step 1: Baseline.** `tests/check.sh unit` on the untouched code → PASS. Record the time. If anything is red, stop and report; no task starts on a red baseline.
- [ ] **Step 2: Negative control.** Add a failing assertion to a scratch test (not committed) → `check.sh` exits 1, prints `FAIL`, and the collect folder exists. Remove it → PASS again.
- [ ] **Step 3: Commit** `"Build loop: tests/check.sh and debug collector"`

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

### Task 2: Metrics endpoint without game code (D14)

**Files:** Modify `Labyrinth.Server/pom.xml` (+ `spring-boot-starter-actuator`, + `micrometer-registry-prometheus`), `application.properties`. Create `Labyrinth.Server/src/test/resources/config/application.properties` (test-only: `management.api.url=http://127.0.0.1:9`). Spring Boot loads `classpath:/config/` *in addition to* the main file and with precedence, so `ApplicationTests` and the new test stop registering in the shared lobby (DESIGN §3.1); all other keys stay. Test `Labyrinth.Server/src/test/java/labyrinth/server/ActuatorEndpointTest.java`.

**Interfaces:** `GET :8081/actuator/prometheus`,
`:8081/actuator/health/{liveness,readiness}`; nothing else exposed; nothing on the
game port. Liveness does not include the DB.

- [ ] **Step 1: Test.** `@SpringBootTest(webEnvironment = RANDOM_PORT, properties = "management.server.port=0")` + `@LocalManagementPort`, asserting:
  - prometheus → 200 containing `jvm_memory_used_bytes`;
  - liveness → 200;
  - game port `/actuator/prometheus` → 404;
  - management port `/actuator/env` and `/actuator/heapdump` → 404;
  - with `spring.flyway.enabled=false`,
    `spring.datasource.hikari.connection-timeout=1000` and an unreachable datasource
    URL, liveness is still 200.
- [ ] **Step 2: Run** → FAIL.
- [ ] **Step 3: Properties.**
  - `management.server.port=8081`
  - `management.endpoints.web.exposure.include=health,prometheus`
  - `management.endpoint.health.probes.enabled=true`
  - `management.endpoint.health.show-details=never`

  Check that the existing custom key `management.api.url` still resolves.
- [ ] **Step 4: Run** `./mvnw -q test` → PASS.
- [ ] **Step 5: Commit** `"Server: expose health and Prometheus metrics on internal port 8081"`

### Task 3: Fake lobby (D15)

**Files:** Create `tools/fake-lobby/fake_lobby.py`, `tools/fake-lobby/test_fake_lobby.py`, `tools/fake-lobby/README.md`

**Interfaces:**
- **CLI:** `fake_lobby.py --port 8080 --ttl 10 [--allow-inject] [--hang]`.
  Standard-library HTTP server, same JSON field names as `management-api.yml`:
  - `id` is a random UUID string;
  - `lastSeen` is ISO-8601 with offset (`2026-12-01T10:00:00Z`), because the
    generated client parses both;
  - no extra fields.

  `--hang` accepts connections and never answers (for F-04b).
- **Endpoints:**

  | Method and path | Behaviour |
  |---|---|
  | `GET /servers` | list of `GameServer` (`id`, `name`, `uri`, `maxPlayers`, `currentPlayerCount`, `status`, `lastSeen`) |
  | `POST /servers` | `GameServerRegistration` → 201 + `GameServer` |
  | `PUT /servers/{id}` | `GameServerUpdate` → 200, or 404 |
  | `DELETE /servers/{id}` | 204, or 404 |
  | `POST /_inject` | list of raw entries (only with `--allow-inject`) |

- **Expiry:** entries expire after `ttl` seconds without a `PUT`.
- **Used by:** Tasks 4, 6, 10 and CI.

- [ ] **Step 1: Tests:**
  - `test_register_then_listed`
  - `test_heartbeat_updates_status_and_players`
  - `test_entry_expires_after_ttl`
  - `test_delete_unknown_is_404`
  - `test_inject_requires_flag`
  - `test_injected_entries_listed_verbatim`
  - `test_post_returns_201_with_uuid_and_last_seen`
  - `test_hang_mode_never_answers` (client timeout 1 s)
- [ ] **Step 2–4:** fail → implement → pass (`python3 -m unittest discover tools`).
- [ ] **Step 5: Verify** that the real server registers: `java -jar … --management.api.url=http://localhost:8080`, then `curl localhost:8080/servers` lists it with `status`.
- [ ] **Step 6: Commit** `"Fake lobby for local and CI tests"`

### Task 4: Container image, protocol smoke, start-time and memory gates

**Files:** Create `Labyrinth.Server/Dockerfile`, `.dockerignore` (context = repo root), `loadtest/smoke/protocol_smoke.py`, `loadtest/smoke/test_protocol_smoke.py`, `tests/gates/start_time.sh`, `tests/gates/memory.sh`, `tests/lib/db_assert.sh`, `tests/levels/image.sh`. Modify `tests/debug/collect.sh` (container, Postgres), `Labyrinth.Server/DOCKER_DEPLOYMENT.md`: replace the outdated `docker run -p 8082:8082` instructions with a pointer to the new Dockerfile and `deploy/`, so the docs don't contradict the new setup.

**Interfaces:**
- **Image:**
  - non-root uid `10001`, entrypoint `java -jar /app/app.jar`;
  - works with `--read-only --tmpfs /tmp`;
  - healthcheck per Global Constraints, using `curl` or `wget` if the base image
    has one, otherwise bash `/dev/tcp`;
  - optional CDS archive `/app/app.jsa` from a build-time training run
    (`-XX:ArchiveClassesAtExit`, `-Dspring.context.exit=onRefresh`), kept only if
    ST-00 improves by ≥ 30 %.
- **Smoke client:** `protocol_smoke.py --url ws://HOST:PORT/game --players 2 [--game] [--name-prefix P] [--timeout S] [-v]`.
  - Minimal RFC 6455 client from the standard library (handshake, masked text
    frames).
  - Default scenario: exit 0 if each player gets `CONNECT_ACK`, both see each other
    in `LOBBY_STATE`, and `DISCONNECT` leaves the lobby empty. Same scenario as the
    Stage 1 protocol test of 11.11.
  - `--game`: the admin sends `START_GAME` `{boardSize:{rows:7,cols:7},
    treasureCardCount:<players>, totalBonusCount:0}` (1 treasure each). Every player
    plays its first turn as the minimal legal turn (`PUSH_TILE` column 1 `DOWN`, with
    a fallback push if refused, `MOVE_PAWN` to its own position). Players 2..n then
    close their socket, so the server's AI plays for them; player 1 stays connected
    and keeps playing minimal turns. Exit 0 on `GAME_OVER` within `--timeout`
    (default 300 s). *(Changed 29.11.: the server AI plays only for players who are
    disconnected with AI on, so `TOGGLE_AI` alone never plays a turn; probe runs
    reached `GAME_OVER` in 6–12 s.)* The disconnected players are stored as bots.
  - `-v` prints every frame sent and received with time and player; on a failure the
    last 20 frames are printed anyway.
  - Player names are `<name-prefix>-<n>`, default `smoke-$RUN_ID`.
  - Reused by Tasks 6, 7, 10, 13 and 17.
- **`tests/lib/db_assert.sh`** (`psql` in the Postgres container):
  - `assert_latest_game_running <instance-id>`: status `IN_GAME`, snapshot row
    present;
  - `assert_latest_game_finished <instance-id> <players>`: `FINISHED`, no snapshot,
    one `player_result` row per player;
  - `assert_no_username_column`.
- **Gate scripts:**
  - `start_time.sh <cpus>` prints seconds from `docker run` → healthy →
    `protocol_smoke` success, 3 runs.
  - `memory.sh` prints peak RSS idle and during a 2-player game.

- [ ] **Step 1: Write** the multi-stage Dockerfile. Build stage `maven:3.9-eclipse-temurin-25` (install Contracts and ManagementClient, `package -DskipTests` server); runtime `eclipse-temurin:25-jre-noble`, pinned by digest.
- [ ] **Step 2: Verify:**
  - `hadolint` clean;
  - `docker build -f Labyrinth.Server/Dockerfile -t labyrinth-server:dev .`;
  - run with `--read-only --tmpfs /tmp --cap-drop ALL --security-opt no-new-privileges`, the App values and the fake lobby → health `healthy`, `id -u` = `10001`;
  - `protocol_smoke.py` → exit 0, and the server shows up in the fake lobby;
  - `trivy image --severity CRITICAL --exit-code 1` → 0.
- [ ] **Step 3: Gate ST-00.** Run `start_time.sh 1.0` and `start_time.sh 0.5`, with and without CDS. Pass: median < 12 s at the chosen CPU limit (the negative control is 0.25). Record the values, then choose `cpus` and CDS. Evidence `ST-00`.
- [ ] **Step 3b: C1-only.** Measure `-XX:TieredStopAtLevel=1` the same way, plus the duration of an AI turn and `P-00` p95 with and without it. Keep it only if the start time improves and neither the AI turn nor p95 gets more than 20 % slower.
- [ ] **Step 4: Gate M-00.** Run `memory.sh` with the planned JVM flags and `mem_limit 300m`. Also record Metaspace after a full game from `/actuator/prometheus` (`jvm_memory_used_bytes{area="nonheap",id="Metaspace"}`); the JRE has no `jcmd`. Set `-XX:MaxMetaspaceSize` = that value × 1.5. Pass: `10 × peak + 600 MB ≤ 3.6 GB`. If it fails, lower heap/limit within the measured need, or apply the DESIGN §5.2 order. Record the final values in CHANGELOG and the Global Constraints. Evidence `M-00`.
- [ ] **Step 4b: Game path.** `protocol_smoke.py --game -v` against the container with a throwaway Postgres (`SPRING_DATASOURCE_*`, Flyway on) → `GAME_OVER`, then `assert_latest_game_finished <instance-id> 2` and `assert_no_username_column`. 3 runs; record the durations. If no run reaches `GAME_OVER` within 300 s, record why, let `--game` stop after each AI has played 3 turns, and check `assert_latest_game_running` instead. The `GAME_OVER` path is then covered by E2E-01 with the real client.
- [ ] **Step 4c: Level `image`.** `tests/levels/image.sh` with the checks from Steps 2 and 4b; `collect.sh` gains the container and Postgres; `tests/check.sh image` → PASS.
- [ ] **Step 5: Commit** `"Container image, protocol smoke test and start/memory gates"`

### Task 5: Lobby library and container autoscaler (D7, D13)

**Files:** Create `deploy/lib/lobby.py`, `deploy/lib/test_lobby.py`, `deploy/app/autoscaler/autoscaler.py`, `deploy/app/autoscaler/test_autoscaler.py`, `deploy/app/autoscaler/labyrinth-autoscaler.{service,timer}`

**Interfaces:**
- **`lobby.py`** (pure, shared by autoscaler, rollout and lobby-exporter):
  - `LobbyEntry(name: str, uri: str, status: str, players: int)` and
    `LobbyView(status: str | None, players: int, matches: int)`.
  - `parse_servers(raw: bytes) -> list[LobbyEntry] | None` returns `None` on
    malformed JSON.
  - `view(entries, name_prefix: str, public_host: str, base_port: int, count: int) -> dict[int, LobbyView]`.
    Instance N matches only `name == f"{name_prefix}{N}"` **and**
    `uri == f"ws://{public_host}:{base_port + N - 1}"`. With several matches the
    busiest wins: most players first, then `IN_GAME` > `FINISHED` > `LOBBY`.
  - `foreign_entries(...) -> int` counts entries with our name pattern and a
    foreign URI.
- **`autoscaler.py`:**
  - `Instance(n: int, running: bool, health: str | None, lobby: LobbyView | None, open_conns: int | None)`.
    `open_conns=None` means unknown, which is treated as busy.
  - `Config(min_free=2, min_running=2, max_instances=10, idle_before_stop=300, unhealthy_before_restart=30)`
    and `Actions(start: list[int], stop: list[int], restart: list[int])`.
  - `decide(instances, lobby_ok: bool, idle_since: dict[int, float], unhealthy_since: dict[int, float], now: float, cfg: Config) -> Actions`
    is pure.
  - "Free" = running, `open_conns == 0` and (no lobby view yet, or
    `LOBBY`/0 players).
  - Start/stop only if `lobby_ok`; restarting unhealthy containers is a local
    signal and also happens without the lobby.
- **`main()`:**
  - inputs: the lobby (`https://mgmt.dvl.spalx.dev/servers`, timeout 5 s);
    `docker compose -p app ps --all --format json` (running and health); Traefik
    `http://<vm-ip>:8899/metrics` (`traefik_open_connections{entrypoint="gameN"}`,
    summed over protocols);
  - actions: start = `docker compose -p app up -d --no-deps game-N`, stop =
    `… stop game-N`, restart = `… restart game-N`;
  - state: idle and unhealthy timestamps in `/run/labyrinth-autoscaler/`;
  - exports `labyrinth_instance_running{env,instance}` and
    `labyrinth_instance_healthy{env,instance}` to
    `/var/lib/node_exporter/textfile/autoscaler.prom` (atomic rename);
  - does nothing if `AUTOSCALER_PAUSE_FILE` exists;
  - runs as a systemd timer on the host.

- [ ] **Step 1: Tests:**
  - `lobby`:
    - `test_match_requires_name_and_uri`
    - `test_busiest_of_duplicates_wins`
    - `test_stage1_names_ignored` (`Team02 Cloud / Autoscale #1`)
    - `test_malformed_json_is_none`
    - `test_foreign_entry_counted`
  - `autoscaler`:
    - `test_starts_missing_free_lowest_first`
    - `test_running_not_yet_in_lobby_counts_as_free`
    - `test_stops_surplus_idle_highest_first_after_300s`
    - `test_never_stops_below_min_running`
    - `test_never_stops_with_open_connections` (lobby says `LOBBY`/0, `open_conns=1`)
    - `test_unknown_open_connections_never_stopped`
    - `test_spoofed_idle_entry_does_not_stop_busy_instance`
    - `test_respects_max`
    - `test_lobby_unreachable_no_start_stop_but_heals`
    - `test_restarts_unhealthy_after_60s`
    - `test_pause_file_does_nothing`
    - `test_min_values_capped_by_max` (staging 1/1/1 never asks for a second
      instance)
    - `test_parse_compose_ps_ndjson_and_array` (Compose ≥ 2.21 prints one JSON
      object per line, older versions an array)
- [ ] **Step 2–4:** fail → implement → pass (`python3 -m unittest discover deploy`).
- [ ] **Step 5: Commit** `"Autoscaler for containers: lobby treated as untrusted, local connection signal, healing"`. After Task 14, diff against the Stage 1 script; differences go into CHANGELOG.

### Task 6: App stack – game containers behind Traefik (D13)

**Files:** Create `deploy/app/compose.yml`, `deploy/app/traefik/traefik.yml`, `deploy/app/traefik/dynamic.yml`, `deploy/envs/{local,staging,prod}.json`, `deploy/scripts/render_env.py`, `deploy/scripts/test_render_env.py`, `tests/security/compose_audit.py`, `tests/security/test_compose_audit.py`, `deploy/local/compose.override.yml`, `deploy/local/README.md`, `tests/levels/stack.sh`. Modify `tests/debug/collect.sh` (Traefik routers, fake lobby).

**Interfaces:**
- **`deploy/local/compose.override.yml`:**
  - Traefik on the `labyrinth` bridge network, game ports published on `127.0.0.1`
    and the laptop's LAN IP (Docker Desktop on Windows and macOS doesn't do
    `network_mode: host` like Linux);
  - the Traefik API on `127.0.0.1:8088` for `collect.sh`;
  - the fake lobby on port 8080 (`--allow-inject`);
  - `LOGGING_LEVEL_LABYRINTH_SERVER=INFO`.

  Until Task 7 the game containers use the built-in in-memory database, and DB
  checks join the level in Task 7. Scripts need Linux or WSL2.
- **`deploy/envs/<env>.json`:** `public_ip`, `internal_ip`, `base_port` (prod 9082,
  staging 9182, local 9082), `instance_count` (10/1/2), `name_prefix`,
  `instance_prefix`, `db_host` (`10.1.2.21` prod, `postgres` staging/local). No
  secrets.
- **`render_env(env: str, role: str, digest: str, values: dict, secrets: dict[str, str]) -> str`**
  with role in `{"app", "db", "ops"}`:
  - app: `IMAGE` (`…@sha256:…`), `INSTANCE_COUNT`, `GAME_PORT_1..10`
    (`base_port + i - 1`), `SERVER_PUBLICHOST`, `SERVER_NAME_PREFIX`,
    `INSTANCE_PREFIX`, `DB_URL`, `DB_APP_PASSWORD`, `MANAGEMENT_API_URL`,
    `VM_IP`;
  - db: `DB_OWNER_PASSWORD`, `DB_APP_PASSWORD`, `S3_ACCESS_KEY`, `S3_SECRET_KEY`,
    `BACKUP_ENV`, `VM_IP`;
  - ops: `NTFY_TOPIC`, `GRAFANA_ADMIN_USER`, `GRAFANA_ADMIN_PASSWORD`.
  - A missing secret raises `KeyError`; values are quoted; only the role's keys
    appear.
- **`compose.yml`:**
  - **traefik** (`network_mode: host`):
    - entry points `game1..game10` on `${GAME_PORT_N}`;
    - a metrics entry point on `${VM_IP}:8899`;
    - docker provider `exposedByDefault: false` on network `labyrinth`;
    - file provider for `dynamic.yml` (`per-ip`: `inFlightReq`; `handshake-rate`:
      `rateLimit`; values from Global Constraints);
    - access log JSON with the client fields dropped.
  - **game-1..game-10** (YAML anchor):
    - network `labyrinth`, no `ports`;
    - labels: router `PathPrefix(`/game`)` on entry point `gameN` → service port
      `${GAME_PORT_N}`, both middlewares;
    - App values and security baseline from Global Constraints.
  - Only `game-1..INSTANCE_COUNT` are ever started.
- **`compose_audit.py <compose files…>`** exits 1 unless every service has:
  - `cap_drop: [ALL]`, `no-new-privileges`, a memory limit;
  - no Docker socket mount (except `cadvisor`, read-only);
  - no `ports` entry that isn't `127.0.0.1:`;
  - `network_mode: host` only for the allowlist (traefik, node-exporter, cadvisor,
    postgres on db-prod, postgres-exporter, loki, grafana).

- [ ] **Step 1: Spike first** (time-box 1 h; results into CHANGELOG):
  - Traefik HTTP routers proxy the game WebSocket (`protocol_smoke.py` through
    Traefik).
  - **F-09:** an idle client for 5 min in the lobby and in a game, with the
    default `readTimeout`, then with `10s`. Choose the value that doesn't drop
    upgraded connections.
  - **S-19:** one IP opening connections on `game1` and `game2`. Is the
    `inFlightReq` counter per router or global?

  Evidence `F-09`, `S-19`.
- [ ] **Step 2: Tests:**
  - `render_env`: prod port 10 = `9091`; staging port 1 = `9182`; staging DB host
    `postgres`; missing `DB_APP_PASSWORD` → `KeyError`; a db role output contains
    no `IMAGE`; values with `$` or spaces are quoted.
  - `compose_audit`: one fixture per rule fails; the real files pass.
- [ ] **Step 3–4:** fail → implement → pass.
- [ ] **Step 5: Verify:**
  - `docker compose --env-file <rendered> -f deploy/app/compose.yml config` for all envs;
  - `compose_audit.py deploy/**/compose.yml` → PASS;
  - **ST-00 through Traefik:** `docker kill game-1` → routable via Traefik again in < 12 s;
  - `tests/levels/stack.sh` with the stack checks from Build loop; `tests/check.sh stack` → PASS;
  - **real client** (manual, 5 min): lobby URL `http://<laptop LAN IP>:8080` → `Team02 Local #1` listed → two clients join, start, one turn each.
- [ ] **Step 6: Commit** `"App stack: game containers behind Traefik with per-IP limits"`

### Task 7: DB stack, roles, migration job, backups (D5, D6)

**Files:** Create `deploy/db/compose.yml`, `deploy/db/compose.staging.yml`, `deploy/db/pg_hba.conf`, `deploy/db/init/01-roles.sh`, `deploy/db/migrate.sh`, `deploy/db/backup/{backup.sh,prune.sh,restore.sh,labyrinth-backup.service,labyrinth-backup.timer,labyrinth-prune.timer,age.pub}`, `tools/restore_from_laptop.sh`, `tools/db_fingerprint.sql`, `deploy/db/maintenance.sql`, `tests/db/test_roles.sh`, `tests/db/test_maintenance.sh`, `tests/backup/test_backup.sh`. Modify `deploy/local/compose.override.yml` (db stack), `tests/levels/stack.sh`, `tests/debug/collect.sh` (row counts, last 5 games)

**Interfaces:**
- **Postgres** `postgres:17.x` (digest), data `/srv/data/postgres`, scram-sha-256,
  `max_connections=40`, `shared_buffers=128MB`.
  - Prod: `network_mode: host`, `listen_addresses=10.1.2.21,127.0.0.1`.
  - Staging: on network `labyrinth`, no listening port outside Docker.
  - `pg_hba`, prod: `labyrinth_app` from `10.1.2.20/32`; `labyrinth_owner` and
    `labyrinth_monitor` from `127.0.0.1/32`; everything else rejected.
  - `pg_hba`, staging: `samenet`.
- **`01-roles.sh`:**
  - creates `labyrinth_owner` (owns DB `labyrinth`), `labyrinth_app` and
    `labyrinth_monitor` (`pg_monitor`);
  - `ALTER DEFAULT PRIVILEGES FOR ROLE labyrinth_owner IN SCHEMA public GRANT SELECT, INSERT, UPDATE, DELETE ON TABLES TO labyrinth_app`;
  - grants `USAGE` on schema `public`;
  - passwords from env, never echoed.
- **`migrate.sh <env>`:** `flyway/flyway` (same major.minor as `flyway-core` in
  `./mvnw dependency:tree`), password via `FLYWAY_PASSWORD`, migrations = the
  server's `db/migration` directory (copied by `deploy.sh`), user
  `labyrinth_owner`. Exit ≠ 0 on failure.
- **`backup.sh <env>`:**
  0. `maintenance.sql` via `psql -U labyrinth_owner`; logs the counts it changed
     (no names).
  1. `pg_dump -Fc --exclude-table-data=game_snapshot` via `docker exec`; abort if
     < 1 KiB.
  2. `age -r "$(cat age.pub)"`.
  3. `aws s3 cp` (`amazon/aws-cli` image, `--endpoint-url https://s3.cloud.dibse.at`)
     to `team02-backups/<env>/<UTC>.dump.age`.
  4. `aws s3api head-object` size check.
  5. Write `labyrinth_backup_last_success_timestamp_seconds{env}` and
     `labyrinth_backup_size_bytes{env}` to the textfile directory (atomic).
  6. No deletes.
- **`maintenance.sql`:** one transaction, idempotent:
  1. `IN_GAME` games whose snapshot `updated_at` is older than 24 h → `ABORTED` with
     `ended_at` = that time; `IN_GAME` games without a snapshot and `started_at` older
     than 24 h → `ABORTED` with `ended_at` = `started_at`; their snapshots deleted;
  2. `FINISHED`/`ABORTED` games with `ended_at` older than 90 days → their
     `game_snapshot` and `player_result` rows deleted, then the `game` row;
  3. reports the number of games per rule.
- **`prune.sh <env>`:** deletes object versions older than 14 days by
  `--version-id`; logs refusals (lock not yet expired) without failing.
- **`restore.sh <env> -`:** reads a plaintext custom-format dump from stdin →
  `pg_restore --clean --if-exists --single-transaction -U labyrinth_owner -d labyrinth`.
- **`tools/restore_from_laptop.sh <env> <object|latest> <age-key-file> <ssh-host>`:**
  download → `age -d` → `ssh <ssh-host> 'sudo -u deploy …/restore.sh <env> -'`.
  The key never leaves the laptop.
- **`db_fingerprint.sql`:** one row per table (`game`, `player_result`): `count(*)`
  and `md5(string_agg(t::text, '|' ORDER BY <pk>))`, plus `count(*)` of
  `game_snapshot` (0 after a restore).
- **Script hygiene:** all scripts `shellcheck` clean, `set -euo pipefail`, no secret
  echoed.

- [ ] **Step 1: Tests:**
  - `test_roles.sh` (local Postgres container + `migrate.sh`):
    - `labyrinth_app` can `SELECT/INSERT/UPDATE/DELETE`;
    - `DROP TABLE game`, `CREATE TABLE x` and `ALTER TABLE game` → permission denied;
    - the server image with `SPRING_FLYWAY_ENABLED=false` against the migrated DB
      passes `protocol_smoke.py`.
  - `test_backup.sh` (local Postgres + local RustFS container with Object Lock
    COMPLIANCE 14 d):
    - rows → backup → fingerprint → drop table → `restore_from_laptop.sh` (local
      ssh replaced by a pipe) → fingerprint equal;
    - empty DB → exit ≠ 0 and the metric file unchanged;
    - corrupted ciphertext → `age` fails, restore not invoked, DB untouched;
    - `grep` for the DB password over all output → no hit.
  - `test_maintenance.sh` (R-07): seed the rows from the catalogue row, run
    `maintenance.sql` twice, check each row; negative control as in the catalogue.
  - `test_backup.sh`, dump scope (R-08):
    - `pg_restore -l` of the dump lists `TABLE public game_snapshot` and no
      `TABLE DATA public game_snapshot`;
    - after the restore `game_snapshot` is empty, and the server image started with
      the seeded game's instance ID logs `Marking orphaned game` and the game is
      `ABORTED`;
    - negative control: a dump without the exclude has the data entry.
  - **S-18 local:** delete by version ID → AccessDenied; with
    `--bypass-governance-retention` → AccessDenied; a plain delete creates a
    delete marker and the version stays.
  - **S-18 negative control:** a governance-mode bucket lets the bypass succeed.
- [ ] **Step 2–4:** fail → implement → pass. If local RustFS ignores COMPLIANCE, stop and report back. The design depends on it.
- [ ] **Step 4b: Level `stack`.** The db stack joins the local override (game containers with `SPRING_FLYWAY_ENABLED=false` after the migration job). Add to `tests/levels/stack.sh`: migration job, `test_roles.sh`, `test_maintenance.sh`, `test_backup.sh`, and `--game` followed by `assert_latest_game_finished`. `tests/check.sh stack` → PASS.
- [ ] **Step 5: Commit** `"DB stack: role split, migration job, nightly cleanup, encrypted backups with Object Lock"`

### Task 8: Agents on every VM (D11, D12)

**Files:** Create `deploy/agents/compose.yml`, `deploy/agents/alloy/config.alloy`, `deploy/agents/alloy/test_redaction.sh`

**Interfaces:**
- **node-exporter** (host network, `pid: host`, rootfs read-only,
  `--web.listen-address=${VM_IP}:9100`, textfile dir
  `/var/lib/node_exporter/textfile`): on every VM.
- **cAdvisor** (host network, `--listen_ip=${VM_IP}`, port 8080, socket read-only):
  app-prod and ops only.
- **Alloy:** app-prod, db-prod, ops; not on staging.
  - reads `/var/lib/docker/containers/*/*-json.log` read-only, takes the container
    name from the `attrs.tag` field (daemon `log-opts tag={{.Name}}`);
  - pushes to `http://10.1.2.10:3100`; labels `env`, `vm`, `container`.
- **Alloy pipeline:**
  1. drop stack-frame lines (`^\s+at `, `^\s+\.\.\. \d+ more`, `^Caused by:`);
  2. mask `(?i)(player:?\s+)\S+`, `(AI( ERROR for)?\s+)\S+`, `(Moving\s+)\S+(\s+to)`
     and `"identifierToken"\s*:\s*"[^"]+"`;
  3. mask `10\.98\.\d+\.\d+` → `10.98.x.x`;
  4. `stage.limit` rate 50 / burst 100 per container, with drop.

- [ ] **Step 1: Test** `test_redaction.sh`: build fixture lines from the code, one line per log statement containing `getUsername()` (`grep -rn 'log\..*getUsername' Labyrinth.Server/src/main`; 29 today), filled with the name `Zelda`. Add a stack trace and a NetBird IP. A new log statement then can't slip through untested. Feed everything through Alloy into a local Loki. Assert via the Loki API: frames dropped, names and IP masked, 500 lines in 1 s → ≤ 150 stored.
- [ ] **Step 2: Verify** `docker compose config`, `compose_audit.py`, and `curl ${VM_IP}:9100/metrics | grep node_load1`.
- [ ] **Step 2b:** Add `test_redaction.sh` to `tests/levels/stack.sh`; `tests/check.sh stack` → PASS.
- [ ] **Step 3: Commit** `"Monitoring agents with log redaction and rate limits"`

### Task 9: Ops stack – metrics, logs, dashboards, alerts (D11)

**Files:** Create `deploy/ops/compose.yml`, `deploy/ops/prometheus/{prometheus.yml,rules/slo.yml,rules/infra.yml,rules/backup.yml,rules/tests/*.yml}`, `deploy/ops/alertmanager/alertmanager.yml`, `deploy/ops/loki/config.yml`, `deploy/ops/blackbox/blackbox.yml`, `deploy/ops/grafana/{provisioning/**,dashboards/overview.json,dashboards/slo.json}`, `deploy/ops/lobby-exporter/{lobby_exporter.py,test_lobby_exporter.py}`, `deploy/scripts/render_targets.py` + `test_render_targets.py`, `tests/levels/full.sh`. Modify `deploy/local/compose.override.yml` (agents, ops, a local webhook sink instead of ntfy), `tests/levels/unit.sh` (`promtool test rules`), `tests/debug/collect.sh` (Prometheus targets, firing alerts)

**Interfaces:**
- **Services:**
  - Prometheus, Alertmanager, blackbox and lobby-exporter: bridge network, ports
    only on `127.0.0.1`;
  - Loki: host network `:3100`, ufw from `10.1.2.0/24`;
  - Grafana: host network `:3000`, admin from env (`GRAFANA_ADMIN_USER` ≠ `admin`),
    anonymous off, sign-up off, brute-force protection on, dashboards provisioned
    read-only.
- **`render_targets.py`:** reads `deploy/envs/*.json` → file_sd JSON for game
  probes (`<internal_ip>:<port>` with labels `env`, `instance=<prefix>N`) and for
  exporters.
- **blackbox module `ws_handshake`:** `prober: tcp`, `query_response`: send
  `GET /game HTTP/1.1` with `Upgrade: websocket`, `Connection: Upgrade`,
  `Sec-WebSocket-Version: 13`, `Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==`, then
  expect `^HTTP/1.1 101`. Probes go through Traefik (internal address).
- **lobby-exporter:** uses `deploy/lib/lobby.py`; serves `:9300`, polls the lobby
  at most every 15 s. Metrics:
  - `labyrinth_instance_players{env,instance}`
  - `labyrinth_instance_in_lobby{env,instance}`
  - `labyrinth_instance_status{env,instance,status}`
  - `labyrinth_lobby_foreign_entries{env}`
  - `labyrinth_lobby_up`
- **Recording rule `labyrinth:joinable:bool{env}`:** 1 if ≥ 1 instance has
  `in_lobby == 1`, status `LOBBY`, `probe_success == 1` and
  `labyrinth_instance_running == 1`. SLI = `avg_over_time` of it.
- **Alerts** (each with one firing and one silent `promtool` case):

  | Alert | Condition | Severity |
  |---|---|---|
  | `GameInstanceDown` | `probe_success == 0` while `labyrinth_instance_running == 1`, > 1 m | critical |
  | `NoFreeInstance` | prod joinable == 0 for 2 m | critical |
  | `SLOBurnFast` | burn rate > 14.4 over 1 h and 5 m | critical |
  | `SLOBurnSlow` | > 6 over 6 h and 30 m | warning |
  | `BackupTooOld` | > 26 h | warning |
  | `BackupMissing` | metric absent for 26 h | warning |
  | `DiskAlmostFull` | > 80 % | warning |
  | `TargetDown` | 5 m | warning |
  | `ContainerRestarting` | > 3 / 15 m | warning |
  | `ContainerUnhealthy` | `labyrinth_instance_healthy == 0` for 2 m | warning |
  | `LobbySpoofing` | `labyrinth_lobby_foreign_entries > 0` for 5 m | warning |
  | `LogsDropped` | `increase(loki_discarded_samples_total[10m]) > 0 or increase(loki_process_dropped_lines_total{reason="ratelimit_drop_stage"}[10m]) > 0` (Prometheus scrapes Alloy :12345) | warning |

- **Loki:** limits per Global Constraints, `retention_period: 168h`, compactor
  retention on.
- **Prometheus:** `--storage.tsdb.retention.time=15d --storage.tsdb.retention.size=6GB`.
- **Alertmanager:** webhook `url_file` = `https://ntfy.sh/<topic>?template=alertmanager`
  (file rendered at deploy time, mode 0600); `group_wait 30s` (sub-route `severity="critical"`: `group_wait 5s`),
  `group_interval 5m`, `repeat_interval 4h`; text = alert + env + instance only.

- [ ] **Step 1: Tests:**
  - lobby-exporter:
    - `test_foreign_team_ignored`
    - `test_stage1_names_ignored`
    - `test_env_split_by_prefix_and_uri`
    - `test_spoofed_uri_counted_as_foreign`
    - `test_lobby_down_sets_up_0`
    - `test_malformed_json_sets_up_0_no_crash`
  - `render_targets`: prod has 10 probe targets, staging 1.
  - `promtool test rules`: firing and silent per alert.
- [ ] **Step 2–4:** fail → implement → pass; `promtool check config`; `amtool check-config`.
- [ ] **Step 4b: Level `full`.** `tests/levels/full.sh` with the checks from Build loop (targets up, probe 101, test alert at the webhook sink, Loki has this run's logs without test names); `tests/check.sh full` → PASS.
- [ ] **Step 5: Commit** `"Ops stack: metrics, logs, dashboards, burn-rate alerts to ntfy"`

### Task 10: Local end-to-end and fault injection

**Files:** Create `tests/faults/{kill_container.sh,db_down_midgame.sh,db_down_at_start.sh,lobby_unreachable.sh,log_flood.sh,lobby_spoof.sh,hung_container.sh,lobby_restart.sh}`, `tests/levels/faults.sh`. Modify `deploy/local/README.md`.

Runs after Task 11 (F-05 and M-01 use `game.js`). F-01 is automated by reconnecting
with the old token, the message the real client sends; `protocol_smoke.py` may gain
that option, with tests.

Each fault script prints the measured times and writes an evidence file. Everything
runs against the fake lobby with `SERVER_PUBLICHOST=<laptop LAN IP>`, and the real
client uses `http://<laptop>:8080` as its lobby. The client builds its lobby access
with the same generated `ServersApi`, so plain HTTP works.

The local override comes from Task 6 (bridge network, INFO logging) and has the db,
agents and ops stacks since Tasks 7–9. Scripts need Linux or WSL2.

- [ ] **Step 1: E2E-01.** All stacks up locally (app with 2 instances, db, agents, ops) → the real client sees `Team02 Local #1` → a 2-player game to `GAME_OVER` → a `player_result` row exists and has no `username` column.
- [ ] **Step 2: F-01.** `kill_container.sh game-1` mid-game, 3 runs. Pass: routable < 12 s (measured only after the restart count has risen), the client reconnects automatically without a dialog (attempt 4–5 of its backoff, so reconnect itself may take up to ~16 s), the same game continues. Negative control: `restart: "no"` → never routable (Traefik's file provider does not gate on health, so a healthcheck-interval control proves nothing).
- [ ] **Step 3: F-02.** Stop Postgres mid-game: the game continues; `PostgresDown` (`pg_up == 0`; `TargetDown` stays silent because the exporter answers) fires; the next game is recorded after the restart.
- [ ] **Step 4: F-03.** Postgres down, restart game-1: healthy < 15 s with no restart loop, games playable; persistence resumes once Postgres is back. Negative control: `SPRING_FLYWAY_ENABLED=true` → crash loop.
- [ ] **Step 5: F-04.** Stop the fake lobby: running games continue, the autoscaler starts and stops nothing, `labyrinth_lobby_up 0`.
- [ ] **Step 5b: F-04b.** Restart the fake lobby with `--hang` during a game in which one player idles. Pass:
  - the 120 s turn timer still fires and passes the turn (with at most a few
    seconds of delay);
  - a disconnected player is still converted to AI after ~30 s;
  - heartbeat errors appear in the log.

  Negative control: without the two `sun.net` timeout properties, the turn timer
  never fires. That is the shared-scheduler effect from DESIGN §3.1.
- [ ] **Step 6: F-05.** `log_flood.sh` sends 1000 malformed messages/s for 5 min to game-1. Pass:
  - game-2 p95 < 200 ms (k6 `GAMES=1` in parallel);
  - growth of the ops data directory < 200 MB;
  - no Prometheus scrape gap;
  - `LogsDropped` fires (via Alloy's `loki_process_dropped_lines_total`, scraped by Prometheus).

  Negative control: Alloy limits off → unbounded growth.
- [ ] **Step 7: F-06.** Restart game-1 with `LABYRINTH_RESTORE_MAX_SNAPSHOT_AGE=1s` after a kill → the game is aborted cleanly and the server is healthy.
- [ ] **Step 7b: F-12.** `lobby_restart.sh`: two smoke players join game-1, no game started, `docker restart game-1`. Pass: reconnect with the old token → `ACTION_ERROR` `PLAYER_NOT_FOUND`; `CONNECT` with a name → both in `LOBBY_STATE` again. Do it once with the real client and note what the player sees (for RUNBOOK and DATENSCHUTZ).
- [ ] **Step 8: F-07.** `lobby_spoof.sh` injects an idle duplicate (same name and URI) and a foreign-URI entry for game-1 while it is in a game. The autoscaler doesn't stop it within 10 min, `rollout.py --dry-run` doesn't pick it, and `LobbySpoofing` fires. Negative control: the open-connections check disabled → it is stopped.
- [ ] **Step 9: F-08.** `hung_container.sh game-2` `docker pause` and SIGSTOP → `ContainerUnhealthy` fires, and the autoscaler restarts it in < 90 s in both cases.
- [ ] **Step 10: M-01.** 10 instances, 2 games via k6 + 8 idle, `docker stats` peak → still within the M-00 criterion.
- [ ] **Step 11: O-01, O-02.** `docker stop game-2` → `GameInstanceDown` on a test ntfy topic (phone). With Traefik still up, the probe fails (TCP to Traefik would stay green).
- [ ] **Step 12: G-01 local.** After a game with players `Alice` and `Bob`, Loki search for `Alice|Bob|10\.98\.` → 0 hits. The same search over `docker logs` → hits (negative control).
- [ ] **Step 12b: Level `faults`.** Register every fault script in `tests/levels/faults.sh`; `tests/check.sh faults` → PASS.
- [ ] **Step 13: Commit** `"Local end-to-end and fault injection"`

### Task 11: Load and abuse tests

**Files:** Create `loadtest/k6/game.js`, `loadtest/k6/flood.js`, `loadtest/k6/malformed.js`, `loadtest/README.md`. Modify `tests/levels/full.sh` (`game.js GAMES=1` for 60 s; `tests/check.sh full` → PASS before the commit).

**Interfaces:**
- **`game.js`:** `-e TARGET -e PORTS -e GAMES -e PLAYERS -e DURATION -e ROTATIONS`.
  The turn logic follows DESIGN §3.1. `TOGGLE_AI` can't hand over the current turn,
  so it isn't used.
  - **Joining:** one VU = one player. It sends `CONNECT` with username
    `k6-<game>-<i>` and remembers `playerId` from `CONNECT_ACK`.
  - **Starting:** once `LOBBY_STATE` lists `PLAYERS` players, the first player
    (`isAdmin`) sends `START_GAME` with `boardSize: {rows: 7, cols: 7}`,
    `gameDurationInSeconds: DURATION` and `totalBonusCount: 0`.
  - **Own turn:** detected when `GAME_STATE_UPDATE.currentTurnInfo.currentPlayerId`
    equals the own `playerId` and `state == WAITING_FOR_PUSH`.
    1. `ROTATE_TILE` × `ROTATIONS`.
    2. `PUSH_TILE {rowOrColIndex: 1, direction: DOWN}`. Always the same push, so it
       is never the reverse of the previous one.
    3. Wait for `state == WAITING_FOR_MOVE`, then `MOVE_PAWN {targetCoordinates:
       <own currentPosition from players[].currentPosition>}`.
  - **Measurement:** trend `move_response_ms` = time from each of these commands to
    the next `GAME_STATE_UPDATE`.
  - **Fallback:** an `ACTION_ERROR` counts in `turn_errors`; the turn is then left to
    the 120 s timer.
  - Thresholds: `move_response_ms p(95)<200`, `ws_connecting p(95)<1000`, errors
    < 1 %. Summary JSON export.
  - `ROTATIONS` ramp = stress mode (P-04).
- **`flood.js`:** one source opens 200 connections to one port → expect ≤ the
  `inFlightReq` limit accepted, while other ports still serve a normal client.
- **`malformed.js`:** invalid JSON, unknown `type`, a 1 MB message → record what
  happens (expected: `ACTION_ERROR`, or close 1009 for oversized). The container
  stays up; anything else becomes a documented residual risk.

- [ ] **Step 1:** Run all three against the local stack. `game.js GAMES=2` passes its thresholds. Evidence `P-00`, `S-01`, `S-02`.
- [ ] **Step 2: Commit** `"k6 load, stress, flood and malformed-input tests"`

### Task 12: Infrastructure as code (D1, D4, D6, D9)

**Files:** Create:
- `infra/{versions,backend,providers,variables,locals,network,volumes,vms,snapshots,firewall,portforward,outputs}.tf`
- `infra/cloud-init/{app,db,ops}.yaml.tftpl`, `infra/cloud-init/prepare-data.sh`
- `infra/team-keys/*.pub`, `infra/deploy-keys/*.pub`
- `infra/tests/plan.tftest.hcl`
- `infra/scripts/{plan_guard.sh,stage1_snapshot.sh}`
- `infra/scripts/fixtures/{plan_ok,plan_deletes_network,plan_touches_stage1_id,plan_updates_prod_vm,plan_unknown_type}.json`
- `tests/boot/{boot_local.sh,assert_host.sh}`
- `infra/README.md`

**Interfaces:**
- **Backend `s3`:**
  - bucket `team02-tfstate`, key `stufe2/terraform.tfstate`;
  - `use_lockfile = true`, `use_path_style = true`,
    `endpoints = { s3 = "https://s3.cloud.dibse.at" }`, `region = "us-east-1"`;
  - `skip_credentials_validation`, `skip_requesting_account_id` and
    `skip_metadata_api_check` = true;
  - `encryption`: `pbkdf2` key provider from `var.state_passphrase`, method
    `aes_gcm`, `enforced = true` for state and plan.
- **`network.tf`:** `cloudstack_network.s2` (Platform values),
  `prevent_destroy = true`. The source-NAT IP comes via `source_nat_ip = true` /
  `source_nat_ip_id`. Check the pinned provider's `r/network` docs first; fallback
  is `cloudstack_ipaddress` with `network_id` (IP 3 of 3, note in CHANGELOG).
  Output `public_ip`.
- **`vms.tf`:** `for_each` over `{ops, app-staging, db-prod, app-prod}`;
  `var.enable_prod` (default `false`) gates db-prod and app-prod; fixed
  `ip_address`; `expunge = true`; `user_data` = rendered template;
  `terraform_data.user_data[each.key]` holds `sha256(rendered)`;
  `lifecycle { replace_triggered_by = [terraform_data.user_data[each.key]] }`.
  *(rev. 08.12.)* The hash is taken over the user data rendered without team keys
  (`module.cloud_init_hash`), so a team key change never replaces a VM; running
  VMs are synced with `infra/scripts/team_users.sh` (boot check B-05).
- **`volumes.tf`:** `cloudstack_disk` (`attach = true`, `d1.10`/`d1.20`),
  `prevent_destroy = true`.
- **`snapshots.tf`:** `cloudstack_snapshot_policy` for the db-prod and app-staging
  data disks: `DAILY`, schedule `30:03`, `timezone = "Europe/Vienna"`,
  `max_snaps = 7`.
- **`firewall.tf`, `portforward.tf`:** only on the s2 IP, `managed = true`, ports
  per Global Constraints, `cidr_list = ["10.98.0.0/16"]`; the prod range is one
  forward with `public_end_port`/`private_end_port`.
- **cloud-init:**
  - users: team users from `infra/team-keys/*.pub` (sudo, key only); `deploy`
    (environment's key from `infra/deploy-keys/`, with the `from=` options, group
    `docker`); `runner` on ops (no docker group, no sudo);
  - SSH: `ssh_pwauth: false`, sshd drop-in;
  - Docker CE pinned major; `/etc/docker/daemon.json` with log-opts incl.
    `tag={{.Name}}` and `live-restore: true`;
  - `age`; ufw per DESIGN §5.3; 1 GB swap on db, staging and ops;
    unattended-upgrades;
  - the runner binary on ops is checksum-verified, not registered;
  - no secrets.
- **`prepare-data.sh`:**
  - **existing filesystem** with label `team02-data`: mount it at `/srv/data`;
  - **no filesystem:** `mkfs.ext4 -L team02-data`, mount, write the marker
    `/srv/data/.team02-<role>`;
  - **no disk:** exit 1.

  Plus a systemd drop-in `RequiresMountsFor=/srv/data` for `docker.service` on the
  db, staging and ops roles.
- **`plan.tftest.hcl`** (`mock_provider "cloudstack"`):
  - with `enable_prod=false`, exactly 2 instances are planned;
  - every firewall `cidr_list == ["10.98.0.0/16"]`;
  - port forwards cover exactly the Global Constraints ports;
  - no `user_data` matches `password|secret|token|BEGIN .*PRIVATE KEY`.
- **`plan_guard.sh <planfile>`** (via `tofu show -json`) exits 1 on:
  - any delete or replace without `ALLOW_DELETE=<address>`;
  - any delete or replace of `cloudstack_network`/`cloudstack_disk` at all;
  - any update or replace of `cloudstack_instance.vm["app-prod"|"db-prod"]`
    without `ALLOW_PROD_VM=<address>`;
  - any resource type outside `{cloudstack_network, cloudstack_ipaddress,
    cloudstack_instance, cloudstack_disk, cloudstack_firewall,
    cloudstack_port_forward, cloudstack_snapshot_policy, terraform_data}`;
  - any Stage 1 ID anywhere in the plan JSON.
- **`stage1_snapshot.sh <label>`** (read-only `cmk`): Stage 1 VM (id, state,
  offering, NIC IP), firewall rules and port forwards on `746aa0a9…`, normalized and
  sorted → `evidence/<date>_I-05-<label>.json`.
- **`boot_local.sh <role> [--no-data-disk] [--memory MB]`:** renders the template
  with test keys and boots it in QEMU from the Ubuntu 24.04 cloud image with a
  blank second disk.
- **`assert_host.sh <role>`** over SSH checks: users, effective sshd config, ufw
  rules vs DESIGN §5.3, docker running, `/srv/data` mounted with marker, swap, no
  password set, unattended-upgrades enabled.

- [ ] **Step 1:** Read the pinned provider's `r/network` docs (source-NAT IP attribute). Then `tofu fmt -check && tofu init -backend=false && tofu validate && tofu test` → PASS.
- [ ] **Step 2:** `plan_guard.sh` against the five fixtures → 0, 1, 1, 1, 1.
- [ ] **Step 3:** `boot_local.sh app`, `db`, `ops` → all assertions PASS. Evidence `B-01..03`.
- [ ] **Step 4: B-04.** `boot_local.sh app-staging --memory 1024`: load the staging images (`docker save | ssh … docker load`), start the staging stacks with the fake lobby, play one `protocol_smoke` game. Pass: `free -m` available ≥ 100 MB and no OOM in `dmesg`.
- [ ] **Step 5: F-10.** `boot_local.sh db --no-data-disk` → `docker.service` inactive, no Postgres. With the disk → started. Evidence `F-10`.
- [ ] **Step 5b: Levels.** Add `tofu fmt -check`, `tofu validate`, `tofu test` and the guard fixtures to `tests/levels/unit.sh`; create `tests/levels/boot.sh` with B-01 … B-04. `tests/check.sh unit` and `tests/check.sh boot` → PASS.
- [ ] **Step 6: Commit** `"IaC: own network, VMs with immutable user data, fail-closed data volumes, plan guard"`

### Task 13: Pipelines and supply chain (D7, D10)

**Files:** Modify `.github/workflows/ci.yml`. Create:
- `.github/workflows/{delivery.yml,ops.yml,codeql.yml}`, `.github/dependabot.yml`
- `deploy/scripts/{rollout.py,test_rollout.py,deploy.sh}`
- `tests/security/host_audit.sh`, `tests/levels/remote.sh`

**Interfaces:**
- **`ci.yml`** (GitHub-hosted, on push + PR, branches `main`, `cloud-project`):
  - `unit`: `tests/check.sh unit` (the existing Server Maven steps move into it; the
    Client tests, coverage summary and line count stay as they are);
  - `lint`: hadolint, shellcheck, yamllint, actionlint, gitleaks, and
    `stage1-id-check` (`! grep -rE '4914418f|deae537a|746aa0a9|3e0ab4e1|6c6705c3|fbedff7e|07187bd7' infra deploy`);
  - `python-tests`; `tofu` (fmt, validate, test, guard fixtures); `promtool` and
    `amtool`; `compose` (config + `compose_audit.py`);
  - `image`: `tests/check.sh image --only` (build, smoke and `--game` against the
    image with fake lobby + Postgres), Trivy CRITICAL gate, `tests/db/test_roles.sh`.
- **`delivery.yml`** (on push to `cloud-project` for app paths, and
  `workflow_dispatch(digest, no_drain)`):
  1. **build:** push `ghcr.io/cl3mi/labyrinth-server:<sha>`, output `digest`.
  2. **deploy-staging:** `runs-on: [self-hosted, team02, ops]`,
     `environment: staging`, `deploy.sh staging <digest>`.
  3. **verify-staging:**
     - `tests/check.sh remote staging` (smoke and `--game` against `10.1.2.30:9182`, probe);
     - `host_audit.sh app-staging`;
     - lobby lists `Team02 Staging #1` with URI `ws://<s2-ip>:9182`.
  4. **deploy-prod:** `environment: production`. *(rev. 08.12.)* No required
     reviewers; runs only when `prod-gate` reads `"live": true` from
     `deploy/envs/prod.json` (the gate is the reviewed merged PR plus `live`).
  5. **verify-prod:** the same checks against prod.

  Concurrency group per environment, `cancel-in-progress: false`.
- **Self-hosted job conditions:** `if: github.event_name != 'pull_request' && github.ref == 'refs/heads/cloud-project'`;
  never check out PR code.
- **`deploy.sh <env> <digest> [--no-drain]`:**
  1. `render_env` for each role (umask 077);
  2. one `ControlMaster` connection per host as `deploy`; copy the stacks and
     migrations;
  3. agents up → db up → `migrate.sh` → traefik up;
  4. recreate stopped game containers on the new image (`up -d --no-start --no-deps`);
  5. running ones via `rollout.py`;
  6. `host_audit.sh` per host;
  7. `trap` removes local rendered files.

  Pause file set during the rollout and removed in the `trap`.
- **`rollout.decide_next(pending: list[Instance], first_seen: dict[int, float], now: float, max_wait: float = 600, batch: int = 1, no_drain: bool = False) -> list[int]`**
  (`Instance` from Task 5):
  - drainable instances first (`open_conns == 0` and `LOBBY`/0 or not in the lobby),
    ascending;
  - then the ones past `max_wait`, longest waiting first;
  - at most `batch` per call; `[]` when nothing is eligible yet;
  - `no_drain`: the first `batch` pending, ascending.
- **`ops.yml`:** on changes in `deploy/ops/**` or `deploy/agents/**` →
  `environment: ops` → `deploy.sh ops`.
- **`host_audit.sh <role>`:**
  - listening sockets (`ss -tlnH`) vs the expected list;
  - `.env` 0600 owner `deploy`; `sshd -T` values; ufw active with the DESIGN §5.3
    rules;
  - containers non-root with `cap_drop`; no published non-loopback ports;
  - **D-03:** all game containers, including stopped ones, on the deployed digest;
  - for data roles: `/srv/data` mounted with marker.

  Fails the deploy on any deviation.
- **`dependabot.yml`:** maven (3 modules), docker, github-actions, weekly,
  `target-branch: cloud-project`. **`codeql.yml`:** on `cloud-project`.

- [ ] **Step 1: Tests** `test_rollout.py`:
  - `test_idle_without_connections_first`
  - `test_lobby_idle_but_connected_not_drained`
  - `test_occupied_chosen_after_600s`
  - `test_batch_limits_selection`
  - `test_empty_when_nothing_eligible`
  - `test_no_drain_returns_batch_ascending`
- [ ] **Step 2–4:** fail → implement → pass.
- [ ] **Step 5:** `actionlint` clean. Then, after the repo owner agrees (done 02.12.): push `stufe2` and open the PR into `cloud-project` → CI green on the PR. Delivery jobs only start after the merge; with no runner yet, cancel them then. Evidence `C-01` (CI run URL).
- [ ] **Step 6: Commit** `"Delivery pipeline: deploy by digest, migration job, drain rollout, host audit"`

> **Milestone: Phase 0 complete** - state must be checkpointed here before continuing.

---

## Phase 1 – first cloud contact (runs in parallel with Phase 0)

### Task 14: Read-only recon of Stage 1 (one SSH connection) – gate RC-01

- [ ] **Step 1: Open one connection.** `ssh -o ControlMaster=auto -o ControlPath=~/.ssh/cm-%r@%h -o ControlPersist=10m team02-game true`.
- [ ] **Step 2: Run one read-only script** over that socket, which reads:
  - `/usr/local/bin/labyrinth-autoscaler.py`, `/etc/systemd/system/labyrinth*`;
  - `/opt/labyrinth/application.properties`, `ls -l /opt/labyrinth`;
  - `cat /home/*/.ssh/authorized_keys`;
  - `lsb_release -a`, `free -m`;
  - `curl -sI` to `https://ghcr.io`, `https://s3.cloud.dibse.at` and
    `https://ntfy.sh` (`head -1` each).

  After review (no secrets), the output goes into `evidence/<date>_RC-01.txt`.
- [ ] **Step 3: Gate RC-01.** Quote the lines where the Stage 1 autoscaler matches lobby entries.
  - Pass: it can't match `Team02 Prod #N`, `Team02 Staging #N` or `Team02 Local #N`.
  - Fail: stop and present name options to the team. No Stage 2 instance
    registers in the real lobby until this passes.
- [ ] **Step 4: Baseline.** `infra/scripts/stage1_snapshot.sh baseline` (read-only API). Evidence `I-05-baseline`.
- [ ] **Step 5: Wrap up.** Team keys → `infra/team-keys/<user>.pub`; autoscaler diff → CHANGELOG; rerun `boot_local.sh` with the real keys; commit `"Recon of stage 1 (read-only)"`.

### Task 15: ⚠ Manual break point – M1 … M6

Hand over to the team with DESIGN §8 M1–M6. Continue only after all of these pass:
- `cmk list projects` works (one read-only call);
- `aws s3api list-buckets` lists both buckets;
- `get-object-lock-configuration` shows `COMPLIANCE`, 14 days;
- `gh api repos/Cl3mi/labyrinth/environments` lists `staging`, `production`, `ops`
  with their branch policies (production without required reviewers, decision
  08.12.);
- `gh secret list --env <e>` lists the M4 names, and `gh secret list` (repository
  level) is empty;
- the fork approval and the rules that apply to `cloud-project` are visible via
  `gh api` (`rules/branches/cloud-project`, not only the ruleset list);
- `infra/deploy-keys/*.pub` are committed; `deploy/db/backup/age.pub` is committed
  **before the first staging deploy** (without it the deploy installs no backup
  units on staging and the restore drill has nothing to restore);
- ~~the M6 mail is sent~~ **skipped** (decision 03.12.: no RAM increase needed, no
  DNS name, so DESIGN §5.2 applies unchanged).

Evidence `S-22`: `evidence/2026-12-09_S-22.txt` (read-only `gh api`; FAIL in part:
the ruleset applies to no branch, so the required checks are not enforced; fix
with the owner token, `HANDOVER.md`, then repeat).

> **Milestone: Manual setup done** - state must be checkpointed here before continuing.

---

## Phase 2 – bootstrap and proof

### Task 16: Bootstrap apply #1 (network, ops, staging)

- [ ] **Step 0: Prerequisites.** PR #76 merged (with Thomas' OK, Task 1 Step 0); every team key that should be on the new VMs merged; `deploy/db/backup/age.pub` merged (it must be there before the first staging deploy, Task 17 Step 3 depends on it).
- [ ] **Step 1: Plan.** (done 03.12., stale: re-plan.) Exact command block: `HANDOVER.md` → "Task 16". `tofu init` → `stage1_snapshot.sh before-p1` → `tofu plan -var enable_prod=false -out p1` → `plan_guard.sh p1` exit 0 → the team looks at the plan (`tofu show p1`). Evidence `I-01` (plan text, scrubbed).
- [ ] **Step 2: Apply.** `tofu apply p1`; CHANGELOG with resource ids. Immediately afterwards:
  - `tofu plan` → "No changes" (I-02);
  - `stage1_snapshot.sh after-p1` → diff with `before-p1` empty (I-05);
  - `cmk list projects` resource counts → the new virtual router isn't counted as a
    team VM.

  Then **one PR, merged before the runner is registered (Step 4):** `public_ip` in
  `deploy/envs/{staging,prod}.json` and `infra/known_hosts` from
  `infra/scripts/collect_host_keys.sh --ops-fingerprint <SHA256:…>` (it reads the
  IP from `staging.json`, so set that first; the deploy reads `known_hosts`; the
  `SSH_KNOWN_HOSTS` variable stays empty unless an override is needed). The
  fingerprint: CloudStack UI → Compute → Instances → `team02-ops` → View console,
  the ED25519 line above the login prompt (`/etc/issue.d/team02-hostkey.issue`).
  If the console does not show it, never accept an unverified key: the fallbacks
  are in `HANDOVER.md`. Deploy jobs queued before this PR fail on the unknown host
  key; after Step 4 cancel that run and let the newest one run (or re-run the
  delivery and the ops workflow once).
- [ ] **Step 3: S-20.** `cmk list firewallrules` / `portforwardingrules` for `<s2-ip>` → exactly the Global Constraints set. On ops and app-staging: `/var/lib/cloud/instance/user-data.txt` starts with `1f 8b` (gzip), `cloud-init status` is `done`, and a second `tofu plan` shows no `user_data` or disk diff. Decide `delete_protection` on the data disks (depends on the CloudStack version).
- [ ] **Step 4: ⚠ M7.** Get a runner registration token (owner only; teammates use the fine-grained token from the shared Proton Drive as `HANDOVER.md` shows, which keeps it out of the shell history), then **one** SSH session `ssh <you>@<s2-ip>` (the runner is in `/opt/actions-runner`, owned by `runner`):
  - `read -rs RUNNER_TOKEN` (paste the token);
  - `sudo -u runner bash -c 'cd /opt/actions-runner && ./config.sh --unattended --url https://github.com/Cl3mi/labyrinth --token "$0" --labels team02,ops --name team02-ops' "$RUNNER_TOKEN"; unset RUNNER_TOKEN` (`config.sh` refuses root and works in its own directory);
  - `sudo bash -c 'cd /opt/actions-runner && ./svc.sh install runner && ./svc.sh start'` (`svc.sh` needs root and the runner directory as working directory; the service runs as `runner`).

  The runner shows "Idle" in GitHub. Deploy jobs that were queued for it start now; a job that waited more than 24 h was cancelled: re-run the delivery.
- [x] **Step 4b: BackupMissing gate.** (done 08.12., before the first apply) Before the first ops deploy, gate the prod branch of `BackupMissing` on prod existing (e.g. `and on() count(up{job="node",env="prod"}) > 0`) plus a promtool case (no prod target → silent); fix "; The" → "; the" in `evidence/2026-11-29_R-02-local.txt`.
- [ ] **Step 5: Ops stack.** Dispatch `ops.yml` → Grafana on `<s2-ip>:3000` (VPN) with the renamed admin. Create personal Grafana accounts (RUNBOOK). Prometheus targets for ops and staging are up.

### Task 17: Staging live and proven

- [ ] **Step 1: C-02, D-03.** Dispatch `delivery.yml` → staging green including `protocol_smoke.py`, `host_audit.sh` and the digest check.
- [ ] **Step 2: S-03.** One game with the real client on staging. Laptop A opens limit+1 connections to 9182 → the extra one is refused while laptop B connects. If both share one counter, source IPs are masked: fix and recheck.
- [ ] **Step 3: R-02, R-03, S-18.** *(rev. 09.12.: no workflow runs backups or faults on staging; these steps run from a laptop over SSH as a team user. Exact commands: `RUNBOOK.md` §7 and §8 Step 3.)*
  1. Start the backup unit on app-staging (`ssh team02-app-staging sudo systemctl start labyrinth-backup.service`, installed by the deploy only if `age.pub` was committed) → an object appears in `team02-backups/staging/`.
  2. On a laptop: download, decrypt, restore into a local Postgres → fingerprints match. This proves the backup without SSH.
  3. Fingerprint of staging (`tools/db_fingerprint.sql` run as `labyrinth_owner` over SSH, RUNBOOK §7) → drop `player_result` → `tools/restore_from_laptop.sh staging latest <key> team02-app-staging` (host alias from the `infra/README.md` SSH config) → fingerprints match. Timed.
  4. Delete the object's version by ID, also with the bypass header → refused.
- [ ] **Step 4: F-11, O-01, D-01.** *(rev. 09.12.: `kill_container.sh` is wired to the local stack; the staging form is in `RUNBOOK.md` §8 Step 4.)* (a) Crash the JVM of game-1 over SSH (`docker exec … kill -SEGV 1`; `docker kill` counts as a manual stop and is not restarted) and time from a laptop until the WebSocket handshake answers 101 → < 12 s, 3 runs. (b) Phone alert: stop the autoscaler timer, hang game-1 (`docker kill --signal=STOP`), `GameInstanceDown` on a phone < 2 min, then resume both (a crash healing in < 12 s never pages: the alert waits 1 min). (c) Idle cold start: with the DB down on an otherwise idle staging VM at `cpus 0.5`, restart game-1 → healthy < 15 s and routable < 12 s; otherwise set `cpus 1.0` (laptop idle start was 13.93 s). (d) Rollback drill: Actions → Delivery → Run workflow with `digest` = the previous digest and `no_drain` → < 5 min from the dispatch.
- [ ] **Step 5: S-11, S-12.** `flood.js` and `malformed.js` against `<s2-ip>:9182` → as locally.
- [ ] **Step 6: S-13, S-14, S-15.**
  - `nmap -Pn -p- <s2-ip>` from the VPN → only 22, 3000, 9082–9091, 9182;
  - `nmap` from ops against `10.1.2.30` → only the §5.3 ports;
  - `trivy image` on the deployed digest → 0 CRITICAL.
- [ ] **Step 7: I-03.** VM replacement drill: change a comment in `app.yaml.tftpl` → the plan shows a **replacement** of `app-staging` (not an update). Then apply with `ALLOW_DELETE`, run the pipeline redeploy, check the data volume is attached with its marker, fingerprints equal. Timed. If the disk isn't re-attached, use the RUNBOOK `cmk` step and note it in CHANGELOG. Stage 1 snapshot diff empty.
- [ ] **Step 8 (cut list): R-06.** Restore from a volume snapshot onto staging → fingerprints equal.

> **Milestone: Staging proven** - state must be checkpointed here before continuing.

### Task 18: Prod (apply #2 + deploy)

- [ ] **Step 1: I-04, I-05.** `stage1_snapshot.sh before-p2` → `tofu plan -var enable_prod=true -out p2` → guard → only creates → the team looks at it → apply → `tofu plan -var enable_prod=true` "No changes" → `stage1_snapshot.sh after-p2`, diff empty.
- [ ] **Step 2: R-04.** `cmk list snapshotpolicies` shows both data volumes.
- [ ] **Step 3: C-03, S-16.**
  - First prod deploy: after Step 1, commit in **one** commit `deploy/envs/prod.json` with `"live": true` and the
    public IP (already there from Task 16), `deploy/db/backup/age.pub`, and
    `infra/known_hosts` with db-prod and app-prod (`collect_host_keys.sh db-prod app-prod`). The push runs the
    delivery: `prod-gate` reads `live` and the same run deploys prod after staging
    passes (no approval step). Until then `live` is `false` and every run ends after
    staging.
  - `live` also switches on prod's scrape and probe targets (`render_targets.py`;
    the push also runs `ops.yml`). Both meanings now flip with the same commit, so
    expect `GameInstanceDown`/probe alerts for prod for the few minutes until the
    first prod deploy is through; they resolve on their own. If prod's deploy
    fails, set `live` back to `false` (stops both) and fix before retrying.
  - The lobby lists `Team02 Prod #1` and `#2` with URIs `ws://<s2-ip>:9082/9083`,
    next to Stage 1's `Team02 Cloud / Autoscale #N`.
  - `host_audit.sh` on app-prod and db-prod → PASS.
  - From app-staging and ops, TCP to `10.1.2.21:5432` times out; from app-prod the
    `labyrinth_app` login works.
- [ ] **Step 4: G-01, G-02.** A test game on prod with players `Alice` and `Bob` → Loki search → 0 hits; `\d player_result` has no `username`.
- [ ] **Step 5: R-05.** The first nightly prod backup is present the next morning and `BackupTooOld` is silent.
- [ ] **Step 6: A-01 start.** Note the go-live time in INDEX. The availability window starts.

> **Milestone: Prod live** - state must be checkpointed here before continuing.

### Task 19: SLO verification, game day, evidence

- [ ] **Step 1: P-01..03.** In an announced window, run `game.js` against prod with `GAMES=10 PLAYERS=4` (ports 9082–9091), split over ≥ 2 laptops (5 games each), 3 runs → median p95 < 200 ms. Take Grafana screenshots during the run (CPU/RAM per container). Source IPs go into the evidence, redacted.
- [ ] **Step 2: P-04.** Stress: ramp `ROTATIONS` until p95 > 200 ms or errors > 1 %. Report the breaking point and which resource saturated first.
- [ ] **Step 3: F-21..23.** `cmk reboot virtualmachine` app-prod → back in the lobby < 60 s, 3 runs.
- [ ] **Step 4: GD-01, PM-01.** Game day, 1 h, announced: the team attacks prod like on 04.02., using only our own IP and our public source (flood, malformed input, reconnect storms). Spoofing tests stay on the fake lobby; never write fake entries into the shared lobby. Write `POSTMORTEM.md` (blameless: timeline, impact on SLIs, causes, actions) for the most significant finding.
- [ ] **Step 5: A-01.** At 13.12. 20:00: `avg_over_time(labyrinth:joinable:bool{env="prod"}[<window>])` ≥ 99.5 %; platform outages listed separately under the rule in DESIGN §6. With go-live around 12.12. the window is about one day, not the 7 days DESIGN targets: report the measured window and its length. Negative control (once, on staging): stop the staging game container for 5 min → the staging SLI drops accordingly.
- [ ] **Step 6: K-01.** `quotaSummary` + `quotaStatement` (since go-live) → cost table per resource, Stage 1 vs Stage 2, with a justification.
- [ ] **Step 7:** A teammate reproduces the restore drill and the kill test. Marked in INDEX.
- [ ] **Step 8: Screenshots:** the merged PR with its approval and the GitHub run through `prod-gate` to prod, Grafana overview + SLO, the ntfy alert, `tofu plan` "No changes", Trivy and CodeQL results.

### Task 20: Documentation for operation

**Files:** Create `cloud-project/stufe2/{RUNBOOK.md,DATENSCHUTZ.md,architektur_stufe2.png}`; finish `CHANGELOG.md` and `evidence/INDEX.md`; link from `README.md`. *(09.12.: drafts of RUNBOOK (English, like the other repo docs) and DATENSCHUTZ (German, it feeds the report) exist; values only known after the apply are marked TODO.)*

- **RUNBOOK covers:**
  - deploy, rollback, restore from a laptop;
  - cutover (`cmk stop/start virtualmachine id=4914418f-…`);
  - add or remove a team member (SSH key, Grafana account);
  - rotate each secret (DB owner and app passwords, S3, ntfy, Grafana, each deploy
    key, API key);
  - replace a VM, including the `cmk` data-volume re-attach;
  - what to do on each alert.
- **DATENSCHUTZ:** the record of processing activities, built from the data
  inventory in DESIGN D12 (copied, not linked):
  - data, purpose, legal basis, retention and location for running games
    (snapshots incl. the 24 h cleanup), the lobby (memory only), game results (90
    days), logs (incl. redaction and the Docker json-log remainder), backups (14 d,
    locked, without snapshot rows), volume snapshots (7 d), metrics;
  - recipients (ntfy.sh without personal data, GitHub, the S3 platform);
  - the recovery targets from DESIGN D6, and what a player sees after a restart in
    the lobby (F-12).

- [ ] **Step 1: D-02.** A fresh agent or teammate follows RUNBOOK "replace a VM" and "rotate the DB app password" on staging using only the doc → it works.
- [ ] **Step 2: S-21.** `gitleaks detect` over the whole repo history → clean; `tofu state pull | grep -E 'PASSWORD|SECRET|PRIVATE'` → no hit. Negative control: a planted fake secret on a scratch branch is found.
- [ ] **Step 3: Commit** `"Stage 2: runbook, data protection record and evidence"` through a reviewed PR.

### Task 21: Report (Stufe 2, German, 4–8 pages)

**Files:** Create `cloud-project/stufe2/bericht_stufe2.md` (+ PDF export). *(09.12.: skeleton with the goals table pre-filled from local evidence exists.)*

Structure from the assignment slides, one source each:
1. **Zielerreichung:** a table of the 11 goals with Stage 2 scope, measured value
   and evidence ID.
2. **Umsetzung und Entscheidungen:** D1–D15, short, with reasons.
3. **Architektur:** `architektur_stufe2.png`, CloudStack services used,
   dependencies.
4. **Verifikation:** `evidence/INDEX.md`, including the failed runs.
5. **Offene Punkte und Reflexion:** DESIGN §10, the residual risks from the threat
   model, the review and what changed, the Stage 3 outlook (today a game is bound to
   one instance; sharing it needs a takeover by game and concurrency control, DESIGN
   §10).

- [ ] **Step 1:** Draft by Thu 10.12.
- [ ] **Step 2:** QM review by Sat 12.12.: every claim has an evidence ID; nothing says "erreicht" without one.
- [ ] **Step 3:** Final Sun 13.12.; submit Mon 14.12.

### Task 22: Presentation and demo (17.12., 15 min)

**Files:** Create `cloud-project/stufe2/Praesentation_Stufe2.pptx`, `cloud-project/stufe2/demo/DEMO.md`, recorded fallback clips

- **`DEMO.md`** has timed steps:
  1. architecture (2 min);
  2. reviewed PR merged → pipeline → staging verified → `prod-gate` (`live`) → rolling deploy (or the recording);
  3. kill a game container → phone alert → the client reconnects to the same game;
  4. the restore evidence and the Object Lock refusal;
  5. the goals table with measured values;
  6. open points and the Stage 3 outlook.
- **Fallback:** every live step has a recorded fallback in case the VPN or the
  platform fails.

- [ ] **Step 1:** Rehearsal Wed 16.12. with a timer; cut to 15 min.

> **Milestone: Stage 2 complete** - state must be checkpointed here before continuing.

Cutover (DESIGN Phase 4) is **not** part of this plan; it is decided together by
the team.
