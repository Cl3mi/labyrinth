# Constraints for every Stage 2 task (read before you start)

## Session guardrails (from the user; these override anything below)
- **No cloud contact:** no CloudStack API (`cmk`), no SSH to any remote host, no `tofu` against the real backend (only `tofu init -backend=false`, `validate`, `test` with mocks), no requests to the shared lobby `mgmt.dvl.spalx.dev`, no ntfy.sh (use a local webhook sink), never touch the Stage 1 VM.
- **Every server you start** (jar, container, test) sets `MANAGEMENT_API_URL` / `management.api.url` to the local fake lobby or to the dead `http://127.0.0.1:9`. Otherwise it registers in the shared lobby other teams use.
- **Allowed network:** pulling Docker images and Maven deps, the Trivy DB, the OpenTofu provider registry, reading public docs.
- **Git:** commit only on branch `stufe2` in `/home/clemi/labyrinth`. Stage explicit paths only (never `git add -A` or `git add .`). Never stage `cloud-project/stufe2/{DESIGN,PLAN,PLAN.state,REVIEW,REVIEW-BRIEF}.md`, the teammates' untracked files `cloud-project/{.~lock.Praesentation_Stufe1.pptx#,Praesentation_Stufe1_kurz.pptx,Sprechtext_Stufe1.md,connect.sh}` or `.superpowers/` (a pre-commit hook blocks them). Never push, never use `gh` to change anything. End every commit message with a blank line and the `Co-Authored-By:` line your own harness gives you for commits.
- **Public repo:** committed files (code comments, READMEs, CHANGELOG, evidence) never mention DESIGN.md, PLAN.md, REVIEW.md or decision IDs such as "D7" or "R-B3"; they state their own reasons. Test IDs (ST-00, F-01, R-07 …) are fine, `evidence/INDEX.md` defines them.
- **Planning docs are read-only for you.** Values the task says to record in "Global Constraints" go into your report; the controller updates the plan.
- **Java:** the host JDK is 27, which breaks Lombok. Build and test with `mvn25` from `tests/lib/tools.sh` (Task 0 creates it), never `./mvnw` on the host JDK.
- **Docker:** prefix test containers, networks and volumes with `s2t-` and remove what you start. Leave the user's other containers (`rag-lab-*`, `recall-*`) alone. Free memory is tight (about 1 GB); keep parallel containers to what the task needs and report an OOM instead of working around it.
- **Manual steps** that need a person (real game client, phone, GitHub settings): never fake them. Skip them and list them in your report under "Manual steps left".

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
    idle host; F-01 and P-00 under load confirm it or it goes back to 1.0),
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
  - Both: `IDLE_BEFORE_STOP=300` s, `UNHEALTHY_BEFORE_RESTART=60` s, runs every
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
  leaves a team laptop or the password manager.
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
    (+ `runner` on ops);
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
- *(rev. 09.12., overrides the next two bullets)* Since 03.12. the planning docs
  are committed for the team, and citing DESIGN sections and decision IDs
  (D1–D15) in committed documents is fine. Each document still states the reasons
  its reader needs; the report explains every decision in its own words. The age
  private key lives on team laptops and in the team's own private channel
  (`../HANDOVER.md`). Current rules: `../PLAN.md` → Global Constraints.
- `DESIGN.md`, `PLAN.md`, `PLAN.state.md`, `REVIEW.md` and `REVIEW-BRIEF.md` in
  `cloud-project/stufe2/` are **local only** (decision 28.11.): listed in
  `.git/info/exclude`, never staged, and the local `.git/hooks/pre-push` rejects any
  push whose commits touch them.
- Committed files never cite them: no "see DESIGN D7" in code comments, READMEs,
  RUNBOOK, CHANGELOG, evidence or the report. Every committed document states the
  reasons its reader needs.
- **Branch model (decision 29.11.):** Tasks 0–13 are built on the branch `stufe2`
  (from `cloud-project` at `a3c9c19`), one reviewed commit per task. When Task 13 is
  done and the user agrees, `stufe2` is pushed and opened as a PR into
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
  - restore drill: one session in Task 17 (laptop → ops → app-staging).
  - Everything else goes through the runner.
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
  are listed in the task report and done with the user in one session; the task
  still completes.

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
| `faults` | 10 | `tests/faults/*.sh` (F-01 … F-12) | 30 min |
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
  negative control), because this plan is not in the repo. Negative controls run at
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
| F-01 | 4 | Kill a game container mid-game | client reconnects without dialog, same game, < 12 s, 3 runs | default healthcheck interval: reconnect fails | 10 |
| F-02 | 4 | DB down mid-game | game continues; alert; next game recorded after recovery | – | 10 |
| F-03 | 4 | DB down at container start | container healthy < 15 s, no restart loop; persistence resumes | `SPRING_FLYWAY_ENABLED=true`: crash loop | 10 |
| F-04 | 9 | Lobby unreachable | games continue; autoscaler idle; `labyrinth_lobby_up 0` | – | 10 |
| F-04b | 4 | Lobby hangs (accepts, never answers) during a game | turn timer and 30 s AI takeover still work | without the `sun.net` timeouts the turn timer never fires | 10 |
| F-05 | 5 | 1000 malformed msgs/s for 5 min | other games p95 < 200 ms; ops data growth < 200 MB; no scrape gap; `LogsDropped` fires | Alloy limits off: growth unbounded | 10 |
| F-06 | 4 | Snapshot older than max age | game aborted cleanly, server healthy | – | 10 |
| F-07 | 5 | Spoofed idle and duplicate lobby entries for an in-game instance | autoscaler and rollout don't touch it; `LobbySpoofing` fires | open-connections check off: instance stopped | 10 |
| F-08 | 4 | Hung container (`docker pause`) | restarted < 90 s; `ContainerUnhealthy` fires | – | 10 |
| F-09 | 2 | Idle client 5 min in lobby and in game via Traefik | still connected | – (the run decides the `readTimeout` value) | 6 |
| F-10 | 4 | VM boot without data disk | docker/Postgres not started | with disk: started | 12 |
| F-11 | 9 | Kill test on staging | < 12 s + ntfy alert on a phone | – | 17 |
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
| S-22 | 7 | `gh api`: fork approval, branch ruleset, env reviewers, no repo secrets | as M4 | – | 15 |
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
| C-01..C-03 | 7 | CI green; staging run; prod run with approval | green | failing test blocks the run | 13, 17, 18 |
| D-01 | 7 | Rollback to the previous digest | < 5 min after approval | – | 17 |
| D-02 | 10 | A teammate follows RUNBOOK "replace VM" + "rotate DB password" | works from the doc alone | – | 20 |
| D-03 | containers | All game containers incl. stopped on the deployed digest | yes | stop one, deploy without recreate: found | 13, 17 |
| O-01 | 9 | `docker stop game-2` → alert on a phone | received < 2 min | – | 10, 17 |
| O-02 | 9 | Game behind Traefik down, Traefik up | probe fails, `GameInstanceDown` fires | TCP probe would stay green | 10 |
| P-00 | 2 | `game.js GAMES=2` locally | thresholds met | – | 11 |
| P-01..P-03 | 2 | `game.js GAMES=10 PLAYERS=4` on prod from 2 laptops | p95 < 200 ms (median of 3) | – | 19 |
| P-04 | 2 | Stress: raise the message rate until p95 > 200 ms or errors > 1 % | breaking point reported | – | 19 |
| A-01 | SRE | Player-visible availability go-live → 13.12. 20:00 | ≥ 99.5 % | stop the staging game for 5 min: the staging SLI drops | 19 |
| K-01 | 11 | `quotaSummary` + `quotaStatement` | cost table | – | 19 |
| RC-01 | anti-goal | Stage 1 autoscaler ignores Stage 2 names | confirmed by code line | – | 14 |
| GD-01, PM-01 | SRE | Game day; blameless postmortem | document exists, actions tracked | – | 19 |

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

