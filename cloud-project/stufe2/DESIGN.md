# Stufe 2 – Engineer it for the Cloud: Design

Status: draft, in team review, revised after the review on 2026-11-28 (`REVIEW.md`,
changes listed in §12) · Team02
Deadlines: report 14.12.2026, presentation 17.12.2026

This document is the basis for implementing Stage 2. Every decision lists the
alternatives we considered and why we chose what we chose, so it can be defended in
front of the jury. Sections marked **⚠ MANUAL** are steps that can only be done by a
person in a web UI (CloudStack, GitHub) or outside the cloud. They contain
click-by-click instructions. A decision that changed after the review is marked
*(rev. R-xx)*, where R-xx is the finding ID in `REVIEW.md`.

---

## 1. Intent

Stage 1 runs the game server on one hand-configured VM (`team02-game-01`, systemd,
autoscaler for 2–10 instances, H2 in-memory). Stage 2 turns that into an engineered
cloud system:

- containerized
- created as code
- delivered through staging to prod by a pipeline
- with persistent, backed-up data
- monitored with alerts
- measured against targets we set ourselves

Why this way:
- **Explainability.** The jury (Gschirr, Hasenjäger, Demetz) grades the presentation
  (15 %) and the report (10 %). Every change needs a reason we can state in one
  sentence.
- **Small, clean footprint.** The lecturers see CloudStack events and the git
  history. Mistakes are made locally, not in the cloud.
- **Stage 1 stays as fallback** until Stage 2 has proven itself; then Stage 2
  replaces it.
- **Competition on 04.02.** Other groups will stress- and pen-test our system using
  the shared protocol, our public source code and probably LLMs. They may build
  their own clients and try "small DDoS" attacks during our presentation (kick-off
  transcript). The system has to hold its ground.

## 2. Goals, non-goals, anti-goals

**Goals (from the slides, Stage 2):** IaC (8), containers, storage / recoverability
(4), security (5), data protection (6), CI/CD with staging → prod (7), observability
(9), performance (2), cost awareness (11), SRE basics, documentation (10).

**Non-goals (Stage 3):** multiple app VMs, load balancing across VMs, shared game
state across VMs, HA of the database, retiring the Stage 1 VM.

**Anti-goals – failure even if it "works":**
- The Stage 1 VM is broken or modified, or its behaviour changes because of Stage 2.
  This includes the Stage 1 autoscaler reacting to Stage 2 lobby entries. Stage 1
  must be startable within seconds at any time.
- Changes to the shared game protocol or to behaviour other groups' clients see.
- Secrets in the repo, in cloud-init User Data, in the OpenTofu state, in logs or in
  evidence files.
- Personal data (player names, NetBird IPs) kept anywhere we claim it is not.
- Infrastructure that only exists because someone clicked it without writing it
  down (as code, or as a documented manual step below).
- Many failed `apply`s or SSH attempts visible in the history.
- A test that cannot fail used as evidence (every check needs a negative control,
  see §6).

## 3. Constraints

| Constraint | Source | Consequence |
|---|---|---|
| 7 VMs, 12 vCPU, 12 GB RAM, 16 volumes, 200 GB, 20 snapshots, 3 public IPs, 1 VPC, 4 networks, 5 buckets / 50 GB S3 | docs/platform | RAM budget in §5.2; 2 of 3 public IPs, 2 of 4 networks, 14 of 20 snapshots |
| Stopped VMs count against the limits | docs/platform | Stopping Stage 1 at cutover frees nothing |
| Platform runs on **one** physical server | docs/platform | No real HA; separate VMs give isolation, not availability |
| No Kubernetes service, no VM backups (snapshots only), S3 has no second copy | docs/platform, docs/object-storage | Docker Compose; backups = encrypted dumps to S3 + volume snapshots |
| Public IPs (172.16.20.0/24) only reachable over the NetBird VPN (10.98.0.0/16); laptops arrive with their NetBird IP, other teams with their source-NAT IP | docs/network, docs/vpn | GitHub-hosted runners cannot reach our VMs → self-hosted runner inside the cloud |
| S3 endpoint `https://s3.cloud.dibse.at` reachable from the internet, path-style only, **one key pair per project** | docs/object-storage | State encryption, encrypted backups, Object Lock in compliance mode |
| API keys are personal | docs/automation | `tofu apply` runs from a person's laptop, not from CI |
| Game protocol and lobby (`mgmt.dvl.spalx.dev`) are shared with all groups and must not change; the lobby API has **no authentication** | course, `management-api.yml` | No game-logic changes; lobby data is untrusted input (D7, D13) |
| SSH rate limits are very low | user | One multiplexed connection per host; deploys use internal SSH from `ops` |
| Port 25 blocked | docs/rules | Alerts via ntfy.sh (HTTPS) |
| Team02's address range is `10.1.2.0/24`; Stage 1's network uses `10.1.0.0/24`, a deviation the lecturers check | docs/network, docs/network_deep-dive | Stage 2 gets its own network in the right range (D1) |
| Our game client retries a lost connection 5 times (1/2/4/8 s backoff, last attempt ≈ 15.5 s); the server converts a player to AI after 30 s | `ReconnectionManager.java:33–34`, `ConnectionCleanupService.java` | Container restart must be routable in < 12 s (D7, D13, §6) |

### 3.1 Facts from the code this design relies on (checked 28.11.)

These facts were read in the repo (`cloud-project` @ `a3c9c19`) and the lobby API
(`management-api.yml`). Each has a consequence in the design, so the app keeps
working after our changes.

| Fact | Where | Consequence |
|---|---|---|
| The server registers `ws://<server.publichost>:<server.port>` (no path) in the lobby; the client appends `/game` itself | `ServerRegistrationService.java`, `Labyrinth.Client/.../UriHelper.java` | Container `SERVER_PORT` = public port; Traefik rule `PathPrefix(`/game`)`; lobby matching on exactly this URI format |
| All custom settings are plain properties: `server.name`, `server.publichost`, `server.port`, `management.api.url`, `labyrinth.instance-id`, `labyrinth.restore.max-snapshot-age` | `@Value` in server code | Set by environment variables (`SERVER_NAME`, `SERVER_PUBLICHOST`, `SERVER_PORT`, `MANAGEMENT_API_URL`, `LABYRINTH_INSTANCE_ID`, `LABYRINTH_RESTORE_MAX_SNAPSHOT_AGE`); no code change |
| `management.api.url` sits in the Actuator's `management.*` namespace but is not an Actuator key | `ManagementClientConfig.java` | Spring ignores unknown keys there; Task 2 tests that it still resolves |
| The lobby client is the generated `resttemplate` client (`new RestTemplate()` → `HttpURLConnection`) with no timeouts | `Labyrinth.ManagementClient/pom.xml` (`<library>resttemplate</library>`), generated `ApiClient` | A hanging lobby blocks the heartbeat call indefinitely; JVM-wide `sun.net.client.defaultConnectTimeout/ReadTimeout` bound it without code (D14) |
| The heartbeat (`@Scheduled`, 1 s), connection cleanup, and the game's **turn timer** (`GameTimer` → Spring `TaskScheduler`) share Spring's single scheduler thread | `ServerRegistrationService.java`, `ConnectionCleanupService.java`, `GameTimer.java` | Without timeouts, a hanging lobby would freeze turn timers in every game. The pool size is **not** raised (more threads would add new concurrency to game code); timeouts are used instead and tested (F-04b) |
| Game state changes are guarded by a read/write lock in `GameService`; every change writes a snapshot asynchronously on one writer thread | `GameService.java`, `JdbcGameRecorder.java` | Hikari pool of 2 is enough; `ROTATE_TILE` load also produces snapshot writes (coalesced) |
| The game writes no files; logs go to the console only | server sources | `read_only` root filesystem + `tmpfs /tmp` works |
| The app needs only `SELECT/INSERT/UPDATE/DELETE` at runtime; IDs are UUIDs, so no sequences | `JdbcGameRecorder.java`, `V1`/`V2` | DML-only runtime role works; Flyway can be disabled in game containers (D5) |
| With the DB down at startup, the restore lookup fails after the Hikari timeout and the server starts without restore | `JdbcGameRecorder.takeOverRunningGame` | Startup is delayed by at most the connection timeout (5 s), no crash (F-03) |
| Our client reconnects 5 times (≈ 15.5 s) with its stored token; the server keeps a disconnected seat for 30 s; a restore only happens if the snapshot is < 120 s old | `ReconnectionManager.java`, `ConnectionCleanupService.java`, `application.properties` | Restart must be routable < 12 s (D13); a reconnect may briefly hold an extra connection, so the per-IP limit has one spare slot (D13) |
| `START_GAME` requires `boardSize` and the admin (the first player); the turn time is fixed at 120 s | `StartGameCommandHandler.java` | The k6 test sends `boardSize` and starts from the first player |
| `TOGGLE_AI` only flips a flag (the `enabled` field is ignored). The server AI plays only for a player who has AI on **and** is disconnected (`Player.isBot()` = `isAiActive && isDisconnected`); the real client runs its own AI. If every player disconnects, the game is aborted without results. *(Corrected 29.11., Task 4 probe.)* | `ToggleAiCommandHandler.java`, `Game.toggleAiForPlayer`, `Player.shouldMoveBePerformedByAi()` | The load test plays real turns (§6). The smoke `--game` lets players 2..n disconnect after their first turn so the server AI plays for them, while player 1 plays on |
| Observed 29.11.: `DISCONNECT` followed by a socket close converts a player to AI twice; once two AI turns started in the same millisecond | Task 4 probe | Our clients only close the socket. Residual risk for other teams' clients (game logic stays unchanged); goes into the report |
| `ROTATE_TILE`, `PUSH_TILE`, `MOVE_PAWN` each answer with a `GAME_STATE_UPDATE` broadcast; `currentTurnInfo` has `currentPlayerId` and `state` (`WAITING_FOR_PUSH`/`WAITING_FOR_MOVE`); `CONNECT_ACK` carries `playerId` | listeners, `GameMapper.java`, Contracts | Basis for the k6 turn logic and the latency SLI |
| Columns and rows at even indices hold fixed tiles; the last push is remembered so it cannot be reversed; a player may move to its own (reachable) tile | `Board.java`, `TurnController.java`, `MovementManager.java` | A legal minimal turn: push column 1 `DOWN` every time (never the reverse of itself), then move to the own position |
| 29 log statements contain player names (5 of them at WARN/ERROR) | server sources | Log level WARN in prod + Alloy masking whose test fixtures are generated from these statements (D12) |
| Every `@SpringBootTest` (`ApplicationTests`) uses `application.properties`, i.e. registers "Group 1" in the **shared** lobby on every `mvn test` | `ApplicationTests.java`, `application.properties` | A test-only `src/test/resources/config/application.properties` points tests to a dead lobby URL (no game code change) |
| Lobby: `POST` → 201 + `GameServer`, `PUT` → 200 or 404 (then the server re-registers), `DELETE` → 204/404; `GET` lists only servers with a recent heartbeat; IDs are UUIDs, `lastSeen` is a date-time | `management-api.yml` | The fake lobby (D15) implements exactly this |
| The build needs JDK 25: on JDK 27 the server doesn't compile (Lombok, `ExceptionInInitializerError: …EndPosTable`); on Temurin 25 all 568 tests pass in 57 s, and with `MANAGEMENT_API_URL=http://127.0.0.1:9` no test reaches the shared lobby | `Labyrinth.Server/pom.xml` (`java.version` 25), baseline run 29.11. | The build loop runs Maven on a JDK 25: natively if installed, otherwise in `maven:3.9-eclipse-temurin-25`, the image CI and the Dockerfile build stage use |

## 4. Approaches

Each block: options considered → choice → reason.

**D1 – Relation to the Stage 1 VM.** *(rev. R-M1)*
(A) Stage 2 in its own new network, (B) import everything and convert the VM in
place, (C) new VMs in the existing network behind the same IP.
→ **A**: new isolated network `team02-s2`, `10.1.2.0/24`, gateway `10.1.2.1`,
offering "isolated-internet", created by OpenTofu, with its own source-NAT public IP
(2 of 3 public IPs, 2 of 4 networks). Stage 1 (`team02-net`, `172.16.20.14`, its VM
and rules) is not referenced by OpenTofu at all.
Reasons:
- Our range is the one the platform convention prescribes, so the 10.1.0.0/24
  deviation stays limited to Stage 1 and disappears in Stage 3.
- No Stage 2 rule lives on Stage 1's IP, so no `import`, no `managed` flag and no
  rule ordering can ever touch Stage 1.
- Everything of Stage 2 is code; Stage 1 is a separate, untouched island.
- Cost: one more public IP, 3.11 €/month.

C was the first choice; it was rejected after the review because it kept the
deviation and made Stage 1's rules share an IP with code-managed rules.

**D2 – Cutover and rollback.**
Clients do not use fixed ports: every instance registers its own `host:port` in the
lobby. Stage 2 therefore runs side by side with Stage 1 on its own IP and ports.
→ **Cutover = stop the Stage 1 VM via the API** (`cmk stop virtualmachine`);
**rollback = start it again** (measured 28 s to lobby in Stage 1). Stage 1's
firewall and port-forwarding rules are never touched.
Lobby names *(rev. R-B4)*: Stage 2 uses `Team02 Prod #N` / `Team02 Staging #N`, not
`Team02 Cloud #N`. That was Stage 1's own name before 11.11., and the Stage 1
autoscaler's matching rule has not been read yet. **Gate:** no Stage 2 instance
registers in the real lobby before the read-only recon (Phase 1) shows that the
Stage 1 autoscaler ignores these names. Until then, every local test uses a fake
lobby (D15).

**D3 – Staging.** separate VM vs. second Compose project on the prod VM.
→ **separate staging VM** (`app-staging`), same image as prod, smaller. Reason: real
isolation from prod.
Because of the RAM limit (§5.2), staging runs its Postgres as a container on the same
VM, with **one** game container and only node-exporter as agent. Trade-offs stated
in the report:
- staging does not test the network path app → DB (same Compose files and images,
  only the host differs);
- staging cannot test log shipping, so the log tests run locally and on prod.

**D4 – VM configuration.** cloud-init User Data vs. Ansible.
→ **cloud-init, rendered by OpenTofu**. Immutable infrastructure: a config change
replaces the VM, data lives on separate volumes. Reasons: no SSH needed for
provisioning (rate limit), one tool, a simple story. Constraint: no secrets in User
Data.

*(rev. R-M2)* With the `cloudstack/cloudstack` provider, a changed `user_data` is
**not** a replacement by default: it is updated in place with a VM stop/start, and
cloud-init does not re-run its per-instance modules. Every instance therefore gets
`lifecycle { replace_triggered_by = [terraform_data.user_data[<role>]] }`, where
`terraform_data` holds the SHA-256 of the rendered template. A config change then
shows up as a planned replacement.

*(rev. 08.12., team handover)* **Team keys are the one exception.** The hash is
taken over the user data rendered **without** team users (a second module
instance with an empty key map), so adding or removing a file in
`infra/team-keys/` never plans a replacement; the instance's `user_data` still
carries every current key, so a new or rebuilt VM gets the whole team. Running VMs
are synced by `infra/scripts/team_users.sh` (run from a laptop by any team user
through ops): it creates the users exactly as cloud-init does, rewrites
`AllowUsers` in the cloud-init sshd drop-in (`sshd -t`, reload), and locks,
expires and empties the keys of users whose file is gone (homes kept). It refuses
to remove the last team user or the invoking one. Cost: a removed key stays usable
on running VMs until the next sync. Reason: teammates join and leave during the
semester, and replacing every VM (prod included) for that would cost a maintenance
window each time.

*(rev. R-M3)* Data volumes are mounted **fail-closed**:
- the docker and compose units get `RequiresMountsFor=/srv/data`;
- a marker file `/srv/data/.team02-<role>` is written when the volume is first
  formatted;
- the database and backup scripts refuse to start without it.

A VM that boots without its data disk therefore never starts an empty database.

**D5 – Database placement.** Postgres container on the app VM vs. dedicated DB VM.
→ **dedicated DB VM for prod** (`db-prod`), data on a separate CloudStack data
volume. Reasons:
- the app VMs become stateless (Stage 3 scaling);
- the DB is not reachable from outside at all;
- there is one place for backups.

Staging: a Postgres container on `app-staging`, on its own data volume (D3).
Rejected:
- one DB server shared by both environments (breaks isolation);
- overcommitted memory limits (OOM kills under exactly the load the competition
  brings).

*(rev. R-M11)* **Two database roles.**
- `labyrinth_owner` owns the schema and is used only by the migration job in the
  pipeline.
- `labyrinth_app` has `SELECT, INSERT, UPDATE, DELETE` on the tables and is the only
  role game containers know.
- Game containers run with `SPRING_FLYWAY_ENABLED=false`; the pipeline runs Flyway
  (the `flyway/flyway` image, the server's own migration files) before the rollout.

Reasons: a compromised game container cannot drop tables. A container that starts
while the DB is down no longer crash-loops in Flyway; it waits for the bounded
restore lookup and then serves games without persistence (fault test F-03).

**D6 – Backups.** *(rev. R-M8)*
- **Nightly dump:** `pg_dump -Fc`, encrypted with `age` (public key on the VM, private
  key only offline with the team). Uploaded to the bucket `team02-backups` under
  `prod/` or `staging/`.
- **Object Lock in compliance mode**, default retention 14 days. Governance mode was
  rejected: the project's single S3 key can bypass it, and the key is the threat we
  defend against. In compliance mode nobody can delete a backup version before its
  retention ends, not even with our own key and not even we ourselves; the dumps are
  small, so the cost is negligible.
- **Pruning:** a weekly job deletes versions older than 14 days by version ID. A plain
  delete only creates a delete marker.
- **Volume snapshots:** a daily snapshot policy for each data volume (keep 7), as an
  OpenTofu resource (`terraform_data.snapshot_policy` running
  `infra/scripts/snapshot_policy.sh`; provider 0.7.0's `cloudstack_snapshot_policy`
  can't read a project volume's policy back, first apply 12.12.).
- **Restore runs from a laptop.** The dump is downloaded and decrypted there, and the
  plain dump is streamed over SSH into `pg_restore`. The age private key never
  reaches a VM, not even via stdin.
- **Dump scope:** `pg_dump -Fc --exclude-table-data=game_snapshot`. The table's
  schema is in the dump, its rows are not. A snapshot is useless after 120 s, but it
  contains names and tokens that the compliance lock would keep undeletable for 14
  days. After a restore, each server marks its running games without a snapshot as
  aborted at start (`JdbcGameRecorder.java:123-152`).
- **Nightly order (03:00):** cleanup (D12) → dump → encrypt → upload.
- **Validation** compares per-table checksums of `game` and `player_result` before
  and after, not row counts; `game_snapshot` must be empty after a restore (R-08).
- **Staging has its own backup job**, so the restore test runs on staging before prod
  exists.
- **Recovery targets** per kind of data (lecture: "ohne Datenverlust"):

  | Data | Max loss | Back within | Mechanism | Test |
  |---|---|---|---|---|
  | Running game | the last change (snapshots are written asynchronously); only if the server is back within 120 s, and clients retry for about 15 s | < 12 s | snapshot, restore at start | ST-00, F-01 |
  | Results | 24 h | < 30 min | nightly dump, restore from a laptop | R-02, R-03 |
  | Whole DB volume | 24 h | measured | volume snapshot | R-06 |
  | DB down | games keep running but are neither recorded nor restorable during the outage | when Postgres is back | – | F-02, F-03 |

**D7 – Delivery.** runner on each app VM vs. pull-based vs. ops VM with runner.
→ **`ops` VM with a GitHub self-hosted runner.**
- GitHub-hosted runners build, test and scan the image and push it to GHCR.
- The `ops` runner deploys to staging and runs smoke tests and checks.
- A manual approval follows (GitHub Environment `production` with a required
  reviewer), then the deploy to prod. *(rev. 08.12., decision of the repo owner,
  09.12. ruling R41)* No required reviewers: a green staging run deploys prod. The
  "approval" before prod is the reviewed, merged pull request (1 approving review
  by a teammate other than the author, CI green) plus `"live": true` in
  `deploy/envs/prod.json` (job `prod-gate`); until `live` is set, runs end after
  staging. A rollback is timed from its workflow dispatch. Cost: no human
  checkpoint between staging and prod within one run.

Reasons: the app VMs get no deploy agent with Docker rights; there is a visible gate
before prod; `ops` is also the bastion and monitoring host. Pull-based delivery was
rejected for Stage 2: it needs more custom code and is harder to explain.

Details:
- **Images are deployed by digest** (`ghcr.io/cl3mi/labyrinth-server@sha256:…`),
  passed from the build job to the deploy jobs. A tag can be moved, a digest cannot.
  *(rev. R-m11)* Image signing with cosign was considered and dropped for Stage 2:
  the same workflow would sign and verify, which adds little against a compromised
  workflow.
- **The pipeline deploys every stack.** cloud-init only prepares the VM (Docker,
  users, data mount, ufw). The deploy job runs, in order:
  1. write `.env`;
  2. agents up;
  3. db up;
  4. **migration job**;
  5. Traefik up;
  6. game containers via the rollout.
- **`ops` has its own workflow** (`ops.yml`, triggered by changes under
  `deploy/ops/`) and is deployed through the same `deploy` SSH path as every other
  VM. The runner itself needs no Docker group *(rev. R-M9)*.
- **Prod deploy is rolling with drain** *(rev. R-B1, R-M10)*:
  - **Instance order:** an instance is recreated when the lobby shows it as `LOBBY`
    with 0 players **and** Traefik reports 0 open connections to it, or after at most
    10 min (then snapshot restore continues the game).
  - **Stopped instances:** they are recreated on the new image without being started,
    so the autoscaler never starts an old image.
  - **Autoscaler:** paused during the deploy.
  - **Rollback:** skips the drain and recreates in batches of 2, so a rollback stays
    under 5 min without 10 JVMs starting at once on 2 vCPU.
- **Lobby data is untrusted** *(rev. R-B1)*: anyone can register, change or delete
  lobby entries.
  - **Matching:** autoscaler, rollout and lobby-exporter match entries by exact name
    **and** exact URI (`ws://<public-ip>:<port>`). When several entries match one
    instance, the busiest one counts.
  - **Destructive actions** (stop, restart while players may be connected) also need
    the local, unforgeable signal `traefik_open_connections{entrypoint="gameN"} == 0`.
  - **Bounded effect:** spoofing can at most make us scale up (bounded by
    `MAX_INSTANCES`), never stop a running game.
- **Load testing in the pipeline:** only a protocol smoke on staging. The SLO load
  test runs once on prod **before cutover** (real players are still on Stage 1), from
  **at least two team laptops over the VPN** (the real path, real source IPs), in a
  documented time window.

**D8 – Repo.** → everything in `Cl3mi/labyrinth` (public): Dockerfile, deploy files,
`infra/`, workflows. Image `ghcr.io/cl3mi/labyrinth-server`. Reason: no extra
repos. *(rev. 08.12.)* The package may stay private (only the repo owner can change
its visibility): the deploy jobs get `packages: read`, and `deploy.sh` logs in on
each VM with the job's `GITHUB_TOKEN` (token on stdin over SSH) just for the pulls
and logs out right after, also on failure. Cost: one more short-lived secret in
transit per deploy. Evidence files are scrubbed of secrets **and** personal data (NetBird IPs,
player names) before commit. The planning documents
(`DESIGN.md`, `PLAN.md`, `PLAN.state.md`, `REVIEW.md`, `REVIEW-BRIEF.md`) were kept
local at first (decision 28.11.); since 03.12. they are committed on purpose, so the
team can review and continue the plan (`HANDOVER.md`). *(rev. 09.12.)* Committed
documents may cite DESIGN sections and D-IDs; each still states the reasons its
reader needs, and the report explains every decision in its own words.

**D9 – Where `tofu` runs.** → from a person's laptop with personal API keys; state in
the S3 bucket `team02-tfstate` with lock file and OpenTofu state encryption
(`enforced`). CI runs only `tofu fmt -check`, `tofu validate` and `tofu test` (no
keys). Reasons: API keys are personal, and `ops` itself is created by `tofu`
(chicken-and-egg). Every apply is preceded by `plan_guard.sh` and followed by the
Stage-1-unchanged check (I-05).

**D10 – Secrets.** GitHub Environment Secrets vs. generated by `tofu` vs. Vault.
→ **GitHub Environment Secrets only** *(rev. R-M9)*: environments `staging`,
`production` and `ops`. No repository secrets: repository secrets are available to
every workflow run on every branch.
- **Deploy keys:** each environment has its own deploy key. In `authorized_keys` it
  is restricted to `from="10.1.2.10",no-agent-forwarding,no-port-forwarding,no-pty`.
- **`.env` on the target VM:** the deploy job writes it (mode 0600, owner `deploy`).
  It stays there, because recreating a container (autoscaler, restarts) needs it.
- **Rotation:** change the secret, then redeploy.

Vault was rejected as an extra service to run and secure for two environments.

**D11 – Observability.** *(rev. R-M5, R-M7, R-m2, R-m15)*
→ Prometheus, Grafana (dashboards as code), Alertmanager, Loki with Alloy,
node-exporter, cAdvisor (only on the 2 and 4 GB VMs), postgres-exporter,
blackbox-exporter, and a small `lobby-exporter`.
- **The probe checks the game, not Traefik.** blackbox-exporter performs a WebSocket
  handshake on `/game` and expects `101 Switching Protocols`. A TCP probe would
  succeed against Traefik even with the game down. Only running instances are
  evaluated: the autoscaler exports `labyrinth_instance_running`.
- **lobby-exporter:** players and status per instance from
  `https://mgmt.dvl.spalx.dev/servers`, plus `labyrinth_lobby_foreign_entries` (entries
  with our name pattern but a foreign URI) for the spoofing alert.
- **Alerts** go to a private ntfy.sh topic (random 32-char name, kept as a secret)
  using ntfy's built-in `alertmanager` template (ntfy ≥ 2.14), so no adapter container
  is needed. No personal data in alerts.
- **SLO alerting** uses a two-window burn rate (SRE workbook), not a single 1-hour
  threshold.
- **Log pipeline limits:** Loki has per-tenant and per-stream ingestion limits and
  7-day retention; Alloy drops stack-trace lines and rate-limits each stream;
  Prometheus has a size limit. A log flood from one container can neither fill the
  ops disk nor take down metrics.

**D12 – Data protection and data inventory.** *(rev. R-M7; data decisions 28.11.)*

Goal 6 asks to process only necessary data; the lecture adds "only as long as
allowed". This is everything the system stores:

| Data | Where | Purpose | Personal data? | Kept |
|---|---|---|---|---|
| Running game: board, loose tile, positions, treasures, turn, timers | `game_snapshot`, rewritten after every change | continue the game after a crash (restored at start if < 120 s old) | – | until the game ends or is aborted; cleanup after 24 h if its instance never comes back |
| Players of a running game: name, colour, reconnect token | same snapshot | reconnect | name: yes; the token only works for this game | as above |
| Lobby before `START_GAME` | memory only | – | – | **not persisted** |
| Finished and aborted games, rankings (`game`, `player_result`) | Postgres | operating statistics (games played and aborted), real data for the restore drill | no: no name after V3, player IDs are random per connection (`PlayerRegistry.java:51`), no IPs | **90 days** |
| Dumps | S3, encrypted | restore (goal 4) | no: snapshot rows are excluded (D6) | 14 days, locked |
| Volume snapshots | CloudStack | restore the whole volume | can contain a game running at 03:30 | 7 days, deletable |
| Logs | Docker json files, Loki | operations | names masked (below), no IPs | 30 MB per container; Loki 7 d |
| Metrics | Prometheus | operations, SLO | no | 15 d |

- **`player_result.username`:** player names were only ever written there, never
  read (the only use is the INSERT, `JdbcGameRecorder.java:94`). The column came in
  with `af6551b` (15.11.) without a stated purpose. Flyway `V3` drops it, and the
  INSERT loses one field. The author confirms before Task 1 that nothing needs it.
- **Lobby not persisted:** the client reconnects with its token only
  (`GameClient.java:230-235`). After a server restart in the lobby phase the token is
  unknown and the server answers `PLAYER_NOT_FOUND`
  (`ConnectCommandHandler.java:96-101`), so players join again by hand. No move has
  been made, so nothing of value is lost. Persisting the lobby would need changes in
  server and client. Test F-12 pins the behaviour.
- **Snapshots** keep names and tokens only while a game runs (needed to resume) and
  are deleted when the game ends or is aborted (`JdbcGameRecorder.java:104`, `:166`).
  A game whose instance never restarts (e.g. not started again after a crash) would
  keep its snapshot forever. A running game changes at least every 120 s (turn
  timer), so the nightly cleanup marks `IN_GAME` games whose snapshot (or, without
  one, whose start) is older than 24 h as `ABORTED` and deletes the snapshot.
- **Results expire:** the same nightly cleanup deletes `FINISHED` and `ABORTED` games
  whose `ended_at` is older than 90 days, with their `player_result` rows. It runs
  before the dump, so no expired row enters a new backup (test R-07).
- **Logs:** the server writes player names in 29 log statements. So:
  - prod runs with `LOGGING_LEVEL_LABYRINTH_SERVER=WARN`;
  - Alloy masks the known name patterns and NetBird addresses before shipping;
  - Loki keeps 7 days;
  - Docker's local json logs (max 30 MB per container) can still contain names until
    they rotate. This is stated in the record of processing activities.
- **No client IPs are stored:** the Traefik access log drops `ClientHost` and
  `ClientAddr`.
- **Proof:** test G-01 searches Loki for the test players' names and for `10\.98\.`
  and expects 0 hits.

The only change to Java code is this one (V3 + INSERT), besides adding the Actuator
dependency.

**D13 – Robustness against the competition.** *(rev. R-B2, R-M4, R-M6)*
Game code stays unchanged, so robustness comes from configuration:
- **Traefik with HTTP routers** in front of all game containers. WebSocket is an
  HTTP upgrade, so Traefik understands it. Per game port:
  - one entry point;
  - router rule `PathPrefix(`/game`)`, so nothing else on the game port is reachable;
  - `inFlightReq` per source IP;
  - `rateLimit` per source IP on handshakes.

  Both use `sourceCriterion.ipStrategy` with depth 0, the connection's real address.
  `X-Forwarded-For` is never trusted, because an attacker can set it.
  - Start values: 5 concurrent connections per IP and router (one full game plus
    one spare for a reconnect that overlaps the old connection) and 5 handshakes/s
    (burst 10) per IP. The final values are chosen after the
    real-client and two-laptop tests (Phase 0/1) and stated in the report.
  - Chosen over TCP routers: TCP routers have no access log, no path rule and no
    per-request limits.
  - Chosen over HAProxy: configured by Docker labels in the same Compose file, and
    does Let's Encrypt itself for `team02.app.dibse.at` later.
- **Traefik runs with `network_mode: host`.** Source IPs are guaranteed real, and
  ufw applies to its ports.
- **Rule for all hosts:** no container publishes a port on a non-loopback address.
  Services that must be reachable from the network (Traefik, Postgres on db-prod,
  node-exporter, postgres-exporter, cAdvisor, Loki, Grafana) use host networking, so
  **ufw is the single firewall on every VM**. Docker-published ports would bypass ufw.
- **Hard limits per game container**, independent of Traefik (Spring Boot
  properties, no code):
  - `SERVER_TOMCAT_MAX_CONNECTIONS=32`, `SERVER_TOMCAT_ACCEPT_COUNT=10`,
    `SERVER_TOMCAT_THREADS_MAX=20`;
  - CPU and memory limits;
  - `restart: unless-stopped`, `stop_grace_period: 30s`;
  - `-XX:+ExitOnOutOfMemoryError`.
- **Fast, honest health:**
  - Healthcheck on `/actuator/health/liveness` (not the DB), `interval 5s`,
    `start_period 60s`, `start_interval 1s`. Traefik only routes healthy containers,
    so this decides when a restarted game is reachable again.
  - Docker does not restart *unhealthy* containers. The autoscaler restarts
    containers that have been unhealthy for > 60 s.
- **CI security gates:** Trivy (image and dependencies, fail on CRITICAL), Dependabot
  and CodeQL (both on `cloud-project`), gitleaks.
- **Known residual risks (report):**
  - lobby squatting from many IPs;
  - message floods inside an open connection (only CPU-limited);
  - the open `NextTreasureCardListener` NPE;
  - a maintainer approving a malicious fork PR, which would run code as root on our
    VMs through the runner.

  All accepted by design (no game changes; no other deploy path into the platform).

**D14 – Metrics and runtime tuning without code.**
- **Metrics:** Actuator + Micrometer Prometheus registry, added **as dependency and
  properties only** (JVM heap, GC, threads, HTTP). Game-level latency is measured
  from outside (k6, blackbox probe); game counts come from the lobby-exporter;
  connection counts from Traefik.
- **JVM** (`JAVA_TOOL_OPTIONS`, final values from the Phase 0 memory and start-time
  gate): `-Xmx192m -XX:+UseSerialGC -XX:ReservedCodeCacheSize=32m
  -XX:MaxMetaspaceSize=<measured × 1.5> -XX:+ExitOnOutOfMemoryError
  -Dsun.net.client.defaultConnectTimeout=2000
  -Dsun.net.client.defaultReadTimeout=3000`.
  - The two `sun.net` properties bound every lobby call (§3.1) without code.
  - `-XX:TieredStopAtLevel=1` and a CDS archive created at image build time are
    kept only if they shorten the start time without slowing AI turns or the load
    test (measured in the gate).
  - The thread stack size stays at the default, because a smaller stack risks a
    `StackOverflowError` in the AI or in Jackson and saves almost no resident
    memory.
- **Database pool:** `SPRING_DATASOURCE_HIKARI_MAXIMUM_POOL_SIZE=2` (the recorder
  uses one writer thread) and `SPRING_DATASOURCE_HIKARI_CONNECTIONTIMEOUT=3000`.

**D15 – Fake lobby for local and CI tests.** *(rev. R-B4, R-B1)*
A small stand-in for the lobby API (`tools/fake-lobby/`, Python standard library,
same four endpoints as `management-api.yml`, plus a test-only endpoint to inject
entries).
- A `--hang` mode accepts connections and never answers, for the hanging-lobby
  test (F-04b).
- Phase 0, CI, the existing `@SpringBootTest` and the fault tests never register
  in the shared lobby.
- Spoofing scenarios can be tested without disturbing other groups.
- Local tests are hermetic.

## 5. Target architecture

### 5.1 Overview

```
 Laptop (NetBird 10.98.x.x)                 GitHub (Actions, GHCR, Environments)
        │                                          ▲  (runner connects outbound)
        ▼                                          │
 172.16.20.14  (Stage 1 network team02-net 10.1.0.0/24 – untouched, not in tofu)
   │ 22, 8082-8091 ──► team02-game-01 (Stage 1, fallback)
 <s2-ip>  (source-NAT IP of team02-s2, created by tofu; firewall: 10.98.0.0/16 only)
   │ 9082-9091 ──► app-prod    [Traefik (host net) → game-1..10 containers; autoscaler; agents]
   │ 9182 ───────► app-staging [Traefik (host net) → game-1; Postgres container; node-exporter]
   │ 22 ─────────► ops :22     [GH runner, Prometheus, Grafana, Alertmanager, Loki, blackbox, lobby-exporter]
   │ 3000 ───────► ops :3000   (Grafana, personal logins)
   │
   └ team02-s2 10.1.2.0/24 (internal only):
        app-prod 10.1.2.20 ──5432──► db-prod 10.1.2.21 [Postgres (host net), data volume, backup, exporter]
        app-staging 10.1.2.30: Postgres container on its own data volume, backup job
        ops 10.1.2.10 ──22 (internal)──► all Stage 2 VMs (bastion / deploy)
        db-prod, app-staging ──HTTPS──► s3.cloud.dibse.at (encrypted dumps, Object Lock)
        alertmanager ──HTTPS──► ntfy.sh   ·   all ──HTTPS──► mgmt.dvl.spalx.dev (lobby)
```

### 5.2 VMs and the RAM budget (limit 12 GB) *(rev. R-B3)*

| VM (tofu name) | Offering | RAM | Volumes | Runs |
|---|---|---|---|---|
| `team02-game-01` | s2.2c4g | 4 GB | root | Stage 1, fallback, not in tofu |
| `team02-app-prod` | s2.2c4g | 4 GB | root | 10 game containers, Traefik, autoscaler, node-exporter, cAdvisor, Alloy |
| `team02-db-prod` | s2.1c1g | 1 GB | root + data 10 GB | Postgres 17, postgres-exporter, node-exporter, Alloy, backup job; 1 GB swap |
| `team02-app-staging` | s2.1c1g | 1 GB | root + data 10 GB | 1 game container, Postgres container, Traefik, node-exporter, backup job; 1 GB swap |
| `team02-ops` | s2.2c2g | 2 GB | root + data 20 GB | runner, Prometheus, Grafana, Alertmanager, Loki, blackbox, lobby-exporter, agents; 1 GB swap |
| **Total** | | **12 GB (limit)** | 8 of 16 volumes | 5 of 7 VMs |

Why each service sits on its VM:

| VM | Why it runs these services |
|---|---|
| `app-prod` | The only VM that takes game traffic. Stateless (data on `db-prod`) so Stage 3 can add more; no deploy agent with Docker rights (D7); no swap because latency matters. |
| `db-prod` | Dedicated VM with its own data volume (D5): data survives VM replacement, Postgres is unreachable from outside and accepts only `app-prod` on 5432. The backup job runs here because the dump is made locally, then age-encrypted to S3. |
| `app-staging` | Real isolation from prod with the same image (D3). Because of the 12 GB limit app and DB share the VM and only node-exporter runs as agent, so staging tests neither the app → DB network path nor log shipping. |
| `ops` | Operations host outside the game VMs (D7, D11). The runner sits inside the cloud network because GitHub-hosted runners cannot reach the VPN, and it deploys to staging and prod. Monitoring lives here so a prod outage does not take the alerts down with it. It is also the only SSH entry from outside (bastion, `ProxyJump`). |
| `game-01` | Stage 1 fallback until Stage 2 went live; parked on 12.12. because stopped VMs still count against the 12 GB (D2); deleted for good on 13.12. |

The budget has no headroom, so it is checked before any IaC is written:
- **Memory and start-time gate (Phase 0):** the real image with the planned limits,
  idle and in a game; the staging profile booted in a local 1 GB VM.
- **Pass criteria:**
  - app-prod: `10 × peak RSS per game container + 600 MB ≤ 3.6 GB`;
  - staging and ops: ≥ 100 MB available memory with all services up, no OOM kill.
- **Other measures:**
  - the k6 load generator never runs on ops (laptops only);
  - Postgres runs with `max_connections=40` and `shared_buffers=128MB`;
  - swap only where latency does not matter (staging, db-prod, ops), never on
    app-prod;
  - the M6 mail (skipped, 03.12.) would have asked the lecturers for a temporary RAM increase while Stage 1 is kept
    as fallback.

If the gate fails, in this order:
1. Lower heap/limits within measured needs.
2. Fewer agents on the VM that does not fit.
3. `MAX_INSTANCES` = what fits, stated as the measured capacity. No overcommit.
4. Only with the team's explicit OK: downscale the *stopped* Stage 1 VM at cutover
   (changes Stage 1).

A VM replacement is destroy-then-create (default), never create-before-destroy. At
the limit there is no room for both.

### 5.3 Ports and rules on `<s2-ip>` (all created by tofu)

| Public port | Target | Firewall source | Why |
|---|---|---|---|
| 9082–9091 | app-prod 9082–9091 | 10.98.0.0/16 | prod game instances #1–#10 |
| 9182 | app-staging 9182 | 10.98.0.0/16 | staging instance (smoke tests) |
| 22 | ops 22 | 10.98.0.0/16 | bastion SSH; other VMs only via `ProxyJump` |
| 3000 | ops 3000 | 10.98.0.0/16 | Grafana |

Stage 1's IP `172.16.20.14` and its rules (22, 8082–8091) are not referenced by
tofu. For the competition we may add `172.16.20.0/24` (other teams' VMs) as firewall
source for the game ports: a one-line change, decided closer to 04.02.
This IP belongs to Stage 2 only, so the firewall uses `managed = true` and the
port-forward script (`infra/scripts/port_forward.sh`, run by `terraform_data`
because provider 0.7.0 can't find project VMs, upstream issue #355) removes any
forward that is not wanted: a rule created by hand is removed at the next apply.
The script creates forwards with `openfirewall=false`, so only our explicit
firewall rules open ports. The rule set is verified
through the API, because a port scan from the VPN cannot tell `10.98.0.0/16` from
`0.0.0.0/0` (§6).

**Host firewall (ufw, default deny inbound) per VM:**

| VM | Allowed inbound |
|---|---|
| all Stage 2 VMs | 22 from `10.1.2.10` (ops) |
| ops | 22 and 3000 from `10.98.0.0/16` (arrive through the VR's port forward with the laptop's address); 3100 (Loki) from `10.1.2.0/24` |
| app-prod | 9082–9091 from `10.98.0.0/16`; exporters and Traefik metrics (`:8899`) from `10.1.2.10` |
| app-staging | 9182 from `10.98.0.0/16`; exporters and Traefik metrics (`:8899`) from `10.1.2.10` |
| db-prod | 5432 from `10.1.2.20`; exporters from `10.1.2.10` |

### 5.4 Instance naming in the lobby *(rev. R-B4)*

| Env | Lobby name | `server.publichost` | `labyrinth.instance-id` |
|---|---|---|---|
| prod | `Team02 Prod #N` | `<s2-ip>` | `prod-N` |
| staging | `Team02 Staging #N` | `<s2-ip>` | `staging-N` |
| local (fake lobby only) | `Team02 Local #N` | laptop | `local-N` |

`instance-id` must be fixed per instance (container hostnames are random), so that
snapshot restore after a container restart finds the right game.

## 6. Goal mapping, SLOs and verification

Every check below has a **negative control**: a deliberate fault that the check must
detect, run at least once. Pass criteria are written into `evidence/INDEX.md` before
the run, and failed runs stay in the evidence. The full test catalogue with IDs is in
`PLAN.md`.

| Goal | Implementation | Proof for the report |
|---|---|---|
| 8 Reproducible / IaC | OpenTofu for network, IP, rules, VMs, volumes, snapshot policies; cloud-init; S3 state with lock and encryption | `tofu plan` = no changes; staging VM replaced from code with data intact, timed; Stage 1 unchanged before/after every apply (API diff) |
| Containers | Multi-stage Dockerfile (Java 25, non-root, read-only), Compose per VM role, deploy by digest | `docker inspect`: every game container (running or stopped) runs the deployed digest |
| 4 Recoverable | DB VM + data volume, fail-closed mount, encrypted dumps with Object Lock (compliance), snapshots; recovery targets per kind of data (D6) | Restore drill on staging from a laptop, checksums equal, < 30 min; delete of a backup version refused; VM without data disk does not start Postgres; kill test continues the same game |
| 5 Secure | VPN-only firewall, bastion, ufw as single host firewall, DB role split, environment secrets with scoped deploy keys, state encryption, Traefik limits, Tomcat caps, container hardening, Trivy, CodeQL, Dependabot, gitleaks | API rule listing + nmap from VPN and from inside; DB reachable only from app-prod (L4 and L7); Trivy 0 CRITICAL on the deployed digest; GitHub settings via API; flood and malformed-input tests |
| 6 Data protection | data inventory (D12); no usernames stored (V3), snapshots deleted at game end and cleaned up after 24 h, results kept 90 days, dumps without snapshot rows, log level + redaction, no client IPs, Loki 7 d, backups 14 d, record of processing activities | `\d player_result`; cleanup test R-07; dump scope R-08; Loki search for test names and NetBird IPs → 0 hits; processing record |
| 7 Controlled delivery | build → test → scan → push → deploy staging → smoke → gate → deploy prod; the gate *(rev. 09.12.)* is the reviewed, merged PR (1 approval + green CI) plus `"live": true` in `deploy/envs/prod.json`, no required reviewers; branch protection; rollback = previous digest | the reviewed PR and the GitHub run through `prod-gate` to prod; rollback rehearsal timed from the dispatch |
| 9 Observable | Prometheus, Grafana, Loki, Alertmanager → ntfy; WebSocket probe | Alert received on a phone during a kill test; probe fails when a game behind Traefik is down |
| 2 Performance | Traefik + limits; k6 load test from two laptops | p95 < 200 ms at 10 games / 40 players; stress test reports the breaking point |
| SRE basics | SLOs, error budget, burn-rate alerts, runbooks, one game day with a blameless postmortem | Grafana SLO panel; postmortem document |
| 11 Cost | `quotaSummary` / `quotaStatement` | Cost table per resource with justification; Stage 1 vs Stage 2 |
| 10 Documented | this doc, `RUNBOOK.md`, report | A teammate rebuilds staging and rotates a secret from the docs alone |

**SLOs** *(rev. R-B2, R-M5)*:

| SLI | SLO |
|---|---|
| Player-visible availability of prod: share of 30 s intervals with ≥ 1 instance listed in the lobby as `LOBBY` **and** passing the WebSocket handshake | 99.5 % over the measurement window (target 7 days; report the actual window); platform outages are excluded only if announced on the platform news page or confirmed by the lecturers |
| Move response: each turn command (`ROTATE_TILE`, `PUSH_TILE`, `MOVE_PAWN`) → the next `GAME_STATE_UPDATE`. k6 plays real, legal turns (rotate, push column 1 `DOWN`, move to the own position), from ≥ 2 laptops over the VPN | p95 < 200 ms at 10 games / 40 players |
| Container crash → our client reconnected to the same game, automatically (no dialog) | < 12 s (client window ≈ 15.5 s) |
| VM reboot → instances in the lobby | < 60 s |
| Game progress lost on a container crash | at most the last move (snapshot after every change) |
| Game after a VM reboot | game state kept; players can rejoin within 30 s after the restore, otherwise the AI plays on |
| Data lost on DB failure / restore time | ≤ 24 h / < 30 min |
| Rollback of a bad release (from the workflow dispatch to all instances on the previous digest) | < 5 min |

## 7. Repository layout (`cloud-project` branch of `Cl3mi/labyrinth`)

```
Labyrinth.Server/Dockerfile                new (replaces the outdated one from branch docker)
Labyrinth.Server/pom.xml                   + actuator, + micrometer-registry-prometheus
Labyrinth.Server/src/.../V3__drop_player_username.sql, JdbcGameRecorder (INSERT)
tools/fake-lobby/                          lobby stand-in for local and CI tests (D15)
tools/restore_from_laptop.sh, tools/db_fingerprint.sql
deploy/
  lib/lobby.py                             lobby parsing and matching (shared)
  app/compose.yml, traefik/, autoscaler/   game containers + Traefik + autoscaler
  db/compose.yml, init/, migrate.sh, backup/   Postgres, roles, migration job, backup/prune/restore
  ops/compose.yml, prometheus/, grafana/, alertmanager/, loki/, blackbox/, lobby-exporter/
  agents/compose.yml, alloy/               node-exporter, cAdvisor, Alloy
  envs/{staging,prod}.json                 non-secret per-env values (public IP, ports, names)
  scripts/render_env.py, rollout.py, deploy.sh
  local/                                   compose override for the laptop
infra/
  versions.tf, backend.tf, providers.tf, variables.tf, locals.tf
  network.tf     (team02-s2 + its source-NAT IP)
  vms.tf, volumes.tf, snapshots.tf, firewall.tf, portforward.tf, outputs.tf
  cloud-init/{app,db,ops}.yaml.tftpl, team-keys/, deploy-keys/ (public keys only)
  tests/plan.tftest.hcl, scripts/{plan_guard.sh,stage1_snapshot.sh}
tests/gates/, tests/boot/, tests/faults/, tests/security/, tests/backup/, tests/db/
loadtest/smoke/, loadtest/k6/
.github/workflows/{ci,delivery,ops,codeql}.yml, .github/dependabot.yml
cloud-project/stufe2/{RUNBOOK,DATENSCHUTZ,CHANGELOG,POSTMORTEM}.md, evidence/, bericht_stufe2.md
cloud-project/stufe2/{DESIGN,PLAN,PLAN.state,REVIEW,REVIEW-BRIEF}.md   planning docs, committed since 03.12. (D8)
cloud-project/stufe2/HANDOVER.md                                    how the team continues
```

The autoscaler from Stage 1 (`/usr/local/bin/labyrinth-autoscaler.py`) is the model
for the container version. Its thresholds stay the same (MIN_FREE=2, MAX=10,
IDLE_BEFORE_STOP=300 s). Changes:
- containers are started with `docker compose up -d --no-deps game-N`, which
  recreates a container on a new image instead of reviving an old one;
- the lobby is matched by name and URI;
- stops require 0 open connections;
- unhealthy containers are restarted.

## 8. Execution plan with manual break points

Order matters: everything that can go wrong goes wrong locally first. Phase 1 (recon
and manual setup) runs in parallel with Phase 0; no `apply` happens before Phase 0 is
complete.

### Phase 0 – Local preparation (no cloud contact, fake lobby only)
Scripts assume Linux or WSL2. Docker Desktop (Windows, macOS) does not support
`network_mode: host` the way Linux does, so the local override runs Traefik on a
bridge network with ports published on `127.0.0.1`. Host networking itself is
verified in the QEMU boot tests and on staging.

**Build loop.** One command, `tests/check.sh`, runs every test that exists so far,
in levels that grow with the stack (unit → image → stack → full → faults). It is
green on the untouched code before the first change, and every task ends with it
green. A failure collects container state and logs, the lobby's entries and the DB
rows into one folder. A fault shows up in the step that caused it, not days later in
the end-to-end test. From the image step on, an automated 2-player game (1 treasure
each, the AI plays after the first turn) runs through the whole path including the
database.

0. Build loop and green baseline on the untouched code.
1. V3 migration, Actuator, fake lobby, image with healthcheck and JVM flags.
2. Memory and start-time gate (§5.2) before writing IaC.
3. Traefik spike: HTTP routers, per-IP limits, idle connections.
4. Compose stacks, autoscaler, rollout, DB roles and migration job, backups (Object
   Lock tested against a local RustFS container), monitoring.
5. The whole stack locally with `docker compose`: play a game with the real client,
   run the fault tests.
6. IaC with `tofu test`, plan guard and QEMU boot tests (incl. staging profile in
   1 GB and a boot without data disk).
7. Pipelines; CI green.

### Phase 1 – Read-only recon of Stage 1 (one SSH session)
One multiplexed SSH connection (`ssh -o ControlMaster=auto -o ControlPersist=10m
team02-game`), only reading:
- autoscaler script, **especially how it matches lobby entries** (gate for D2);
- systemd units, `application.properties`, jar build date;
- team public keys (`/home/*/.ssh/authorized_keys`);
- OS version, `free -m`;
- egress tests (`curl -I https://ghcr.io`, S3, ntfy.sh).

No change on the VM. In addition, one read-only API snapshot of Stage 1's VM and
rules serves as the baseline for the "Stage 1 unchanged" check.

---
#### ⚠ MANUAL M1 – CloudStack API keys (Web UI only)
*Needed for: `tofu`, `cmk`. Skip if you already have working keys for `cmk`;
generating new ones invalidates the old ones.*
1. Connect NetBird (`netbird up`), open https://cloud.dibse.at → **Sign in with SSO** → mci4me login.
2. Top right: click your **user name** → **Profile**.
3. At the top of the profile page click **Generate keys** (key icon) → confirm with **OK**.
4. The page now shows **API Key** and **Secret Key**. Copy both into your password manager.
5. On your laptop (not in any file in the repo), e.g. in `~/.config/team02/env` with mode 600:
   ```sh
   export CLOUDSTACK_API_URL=https://cloud.dibse.at/client/api
   export CLOUDSTACK_API_KEY=<API Key>
   export CLOUDSTACK_SECRET_KEY=<Secret Key>
   ```
6. Verify with one read-only call: `cmk list projects`.

#### ⚠ MANUAL M2 – S3 buckets (Web UI) and Object Lock configuration (CLI)
*Needed for: OpenTofu state, DB backups. Bucket names are global on the platform.*
First try the API (`cmk create bucket …`, CloudStack ≥ 4.19 has `createBucket`). If
it works, the commands go into `infra/scripts/` and this step becomes code.
Otherwise:
1. In cloud.dibse.at, top bar **project selector** → choose **team02** (otherwise the bucket lands in your personal account, which has no quota).
2. Left menu **Storage** → **Buckets** → button **Create Bucket** (top right).
3. First bucket:
   - **Name:** `team02-tfstate`
   - **Object storage:** the only pool offered
   - **Quota:** `1` (GB)
   - **Versioning:** on · **Encryption:** off (the platform's object store has no SSE key, so with it on every write fails; the state is encrypted by OpenTofu, backups by age) · **Object Lock:** off
   - **Policy:** `Private`
   - → **OK**
4. Second bucket, same dialog: **Name** `team02-backups`, **Quota** `10`, **Versioning** on, **Encryption** off, **Object Lock on** (only possible at creation), **Policy** `Private` → **OK**.
5. Click `team02-tfstate` → in the details panel copy **Access Key** and **API Secret Key** (the same pair for all buckets of the project). *(rev. 09.12.)* The team keeps them in `team02-shared.env` on the shared, password-protected Proton Drive (`HANDOVER.md`).
6. Add to your local env file:
   ```sh
   export AWS_ACCESS_KEY_ID=<Access Key>
   export AWS_SECRET_ACCESS_KEY=<API Secret Key>
   export TF_VAR_state_passphrase=<new random passphrase, ≥ 16 chars; kept in team02-shared.env on the shared Proton Drive>
   ```
7. Set the default retention, compliance mode, 14 days (needs the AWS CLI; it was tested against a local RustFS container in Phase 0 first):
   ```sh
   aws --endpoint-url https://s3.cloud.dibse.at s3api put-object-lock-configuration \
     --bucket team02-backups --object-lock-configuration \
     '{"ObjectLockEnabled":"Enabled","Rule":{"DefaultRetention":{"Mode":"COMPLIANCE","Days":14}}}'
   aws --endpoint-url https://s3.cloud.dibse.at s3api get-object-lock-configuration --bucket team02-backups
   ```
   Save the second command's output as evidence.
8. The first upload into a new bucket fails once with `503 SlowDown` (known RustFS bug). Tools retry; nothing to do.

#### ⚠ MANUAL M3 – Backup key pair (your laptop, offline)
1. `age-keygen -pq=false -o team02-backup.key` (age ≥ 1.4 otherwise makes a post-quantum key that `backup.sh` and the VMs do not accept) (package `age`).
2. Keep the **whole file** in the team's own private channel (*rev. 09.12.:* not the shared Proton Drive, which teammates most likely can only download from; e.g. a Proton Drive folder owned by whoever creates the key, shared with the others; at least two teammates must be able to open it; `HANDOVER.md`). It is the only way to read backups. It never goes onto a VM, into GitHub, into the repo or into a chat.
3. Commit only the line `# public key: age1...` as `deploy/db/backup/age.pub`, **before the first staging deploy**: without it the deploy installs no backup units on staging (a warning only) and prod refuses to deploy.

#### ⚠ MANUAL M4 – GitHub settings, environments and secrets (GitHub UI or `gh`)
1. https://github.com/Cl3mi/labyrinth → **Settings** → **Environments** → **New environment** → `staging` → **Configure environment**:
   - **Deployment branches and tags:** *Selected branches* → add `cloud-project`.
   - **Environment secrets → Add secret:**
     - `DB_OWNER_PASSWORD`, `DB_APP_PASSWORD` (random, 32 chars each)
     - `S3_ACCESS_KEY`, `S3_SECRET_KEY` (from M2 step 5)
     - `DEPLOY_SSH_KEY` (private key of a key pair made only for staging deploys: `ssh-keygen -t ed25519 -N "" -C deploy-staging -f team02-deploy-staging`; commit the `.pub` to `infra/deploy-keys/staging.pub`)
2. **New environment** `production`:
   - **Required reviewers:** tick it, add at least two team members → **Save protection rules**. *(rev. 08.12.: not set, decision of the repo owner; the prod gate is `"live": true` in `deploy/envs/prod.json`, see the delivery decision.)*
   - **Deployment branches:** `cloud-project` only.
   - **Secrets:** the same names with **different** values, and a separate key pair `team02-deploy-prod`.
3. **New environment** `ops`:
   - **Deployment branches:** `cloud-project` only.
   - **Secrets:**
     - `DEPLOY_SSH_KEY` (separate key pair `team02-deploy-ops`)
     - `NTFY_TOPIC` = `team02-alerts-` + `openssl rand -hex 16`
     - `GRAFANA_ADMIN_PASSWORD` (random)
     - `GRAFANA_ADMIN_USER` (not `admin`)
   - **No repository secrets at all.**
4. **Settings → Actions → General:**
   - "Fork pull request workflows from outside collaborators" → **Require approval for all outside collaborators**
   - "Workflow permissions" → **Read repository contents**
   - "Allow GitHub Actions to create and approve pull requests" → **off**
5. **Settings → Code security:** enable **Secret scanning** and **Push protection**.
6. **Settings → Branches → Add branch ruleset** for `cloud-project`:
   - require a pull request before merging, with 1 approving review;
   - require the status checks "Build & Test" and "Lint" (the job names in
     `.github/workflows/ci.yml`) to pass;
   - block force pushes and deletion.

   *(rev. 09.12., S-22)* The ruleset exists with exactly these rules, but its
   branch condition is empty, so it applies to no branch; only the classic
   branch protection (1 approval, no force push, no deletion) is in force. Fix:
   target `refs/heads/cloud-project` (owner token, `HANDOVER.md`).
7. Alternative to all of the above: the `gh secret set` / `gh api` commands from
   `infra/scripts/github_setup.md`, run with `! <command>`.
8. *(rev. 08.12.)* The repository is personal: only the owner may set environment
   secrets and variables or create runner registration tokens. Teammates do these
   with the fine-grained token kept on the team's shared drive. The repository
   variable `DELIVERY_ENABLED` is already `true`. `SSH_KNOWN_HOSTS` is optional:
   the deploy reads the committed `infra/known_hosts` when the variable is empty.

#### ⚠ MANUAL M5 – ntfy on your phone
Install the **ntfy** app → **+** → **Subscribe to topic** → server `ntfy.sh` (default) → topic = value of `NTFY_TOPIC`. Optional: add teammates.

#### ⚠ MANUAL M6 – Mail to the lecturers (outside the cloud) — *skipped (decision 03.12.)*
*Not sent: no RAM increase needed and no DNS name for now, so §5.2 applies unchanged; TLS stays out of Stage 2.*
To Stefan Gschirr (contact for platform issues). Draft in `infra/scripts/mail_lecturers.md`. Two requests:
1. Enable `team02.app.dibse.at` and `*.team02.app.dibse.at` → `<s2-ip>` (for TLS later; Stage 2 works without it).
2. A temporary RAM increase (e.g. +4 GB until 04.02.) while the Stage 1 VM is kept as fallback next to Stage 2. If refused, §5.2 applies unchanged.

---

### Phase 2 – Bootstrap (cloud changes, as few applies as possible)
1. `tofu init` (S3 backend) → `tofu plan -var enable_prod=false` → `plan_guard.sh`
   → review the plan together. Stage 1 baseline taken (I-05).
2. `tofu apply` #1: network `team02-s2`, volumes, `ops`, `app-staging`, firewall
   and port forwards, snapshot policy for staging. cloud-init brings each VM up
   without SSH. Afterwards: `tofu plan` = no changes, Stage 1 unchanged, and the
   project's VM count shows that the new virtual router is not counted against our
   VMs. Commit the public IP to `deploy/envs/*.json`. *(rev. 08.12.)* Then
   `infra/scripts/collect_host_keys.sh --ops-fingerprint <ED25519 fingerprint
   from the ops console>` writes the VMs' SSH host keys to `infra/known_hosts`;
   commit it (public data; the deploy and `team_users.sh` check every connection
   against it; a rebuilt VM needs a new commit).

#### ⚠ MANUAL M7 – Register the self-hosted runner
The registration token is valid for 1 h and is a secret, so it is not put into
cloud-init. Only the repo owner may create it; teammates use the fine-grained token
from the team's shared drive for the `gh api` call below. Either:
- **GitHub UI:** repo **Settings** → **Actions** → **Runners** → **New self-hosted runner** → Linux x64 → copy the token from the `./config.sh --url ... --token XXXX` line, **or**
- `gh api -X POST repos/Cl3mi/labyrinth/actions/runners/registration-token`.

Then **one** SSH session to `ops` (`<s2-ip>:22`) runs `config.sh` with labels
`team02,ops` as user `runner` and installs it as a service. This is the only SSH
session to a new VM during the bootstrap.

3. First pipeline run → staging. Smoke test, first backup, restore drill from a
   laptop, kill test with phone alert, rollback drill, VM replacement drill.
4. `tofu apply` #2: db-prod, app-prod, snapshot policy for db-prod (only after
   staging is proven).
5. Pipeline → `prod-gate` (`"live": true`, set in a reviewed PR) → prod. Prod instances appear in the lobby as
   `Team02 Prod #N` next to Stage 1's `Team02 Cloud / Autoscale #N`. The
   availability measurement starts.
6. SLO load test on prod (10 games / 40 players, two laptops) in a documented
   window, before cutover.

#### ⚠ MANUAL M8 – Snapshot policy fallback (only if the tofu resource fails)
Storage → Volumes → `team02-db-prod-data` → button **Recurring Snapshots** →
**Daily**, time 03:30, timezone Europe/Vienna, **Keep** 7 → **OK**; same for
`team02-app-staging-data`.

### Phase 3 – Verification, game day, report
All tests from the catalogue in `PLAN.md`, logged with date and result in
`evidence/INDEX.md`, which is report chapter 4. Each INDEX entry repeats its
catalogue row, so INDEX reads on its own. One game day: the team attacks its
own prod system like on 04.02. (announced window, only our own IP, using our public
source), then writes a blameless postmortem.

### Phase 4 – Cutover (date decided together, before 17.12. or after)
`cmk stop virtualmachine id=<team02-game-01>` → Stage 1 instances disappear from the
lobby, only Stage 2 is left. **Rollback:** `cmk start virtualmachine ...`. Stage 1
is deleted only in Stage 3.
*(rev. 12.12. evening, PK-01: done differently. Since a stopped VM still counts
against the RAM limit, Stage 1 was parked instead: stop, root snapshot, template,
destroy with expunge. Network, IP and firewall rules stay; restore from the template
in ~5 min, RUNBOOK §13.)*
*(rev. 13.12.: the team decided not to restore Stage 1. Template, snapshots, network
`team02-net`, IP 172.16.20.14 and keypair `team02-key` deleted; PK-01 follow-up.)*

#### ⚠ MANUAL M9 – Emergency access (Web UI only)
If SSH to a VM fails: Compute → **Instances** → VM → **View Console** (monitor icon).
New VMs have no password user, so the console only helps with reading boot output.
Recovery for new VMs is "replace via `tofu`", by design.

## 9. Rollback and fallback

| Failure | Action | Time |
|---|---|---|
| Bad release | re-run the deploy with the previous digest (`no_drain`, batches of 2) | < 5 min from the dispatch |
| Broken app VM | `tofu apply -replace=...` | ~5 min |
| VM replaced, data volume not attached | services refuse to start (marker file); re-attach with the `cmk` step in RUNBOOK | ~10 min |
| Broken DB | restore the latest dump from S3 into a fresh DB volume (from a laptop) | < 30 min |
| Stage 2 broken overall | rebuild from code (`tofu apply`, I-03) and restore the latest dump (R-03); Stage 1 no longer exists (deleted 13.12.) | ~30 min |
| `tofu` would touch something unexpected | never apply; `plan_guard.sh` fails | – |

## 10. Risks and open points

- No RAM headroom until Stage 1 is deleted (Stage 3); stopped VMs still count.
  Mitigated by the gate in §5.2. *(Resolved 12.12.: Stage 1 parked, 8 of 12 GB used, PK-01; deleted for good 13.12.)*
- Staging shares one VM between app and DB and ships no logs, so it does not test the
  app → DB network path or log shipping.
- The platform is a single server, so our availability SLO depends on it; announced
  platform outages are excluded from the error budget and documented.
- Lobby squatting and the NPE remain (no game changes). Lobby spoofing can make us
  scale up, never stop games.
- Other groups on the VPN can reach the game ports (wanted) and Grafana's login page
  (personal accounts, renamed admin, brute-force protection; a lockout of one account
  does not lock the others).
- Hairpin NAT (a VM reaching its own network's public IP) is not documented for the
  platform. All automated probes use internal addresses; the public path is measured
  from laptops.
- Whether Traefik's entry-point `readTimeout` affects upgraded WebSocket connections is
  not documented; tested in Phase 0 (idle-connection test) before values are fixed.
- CloudStack UI labels may differ slightly from those named in the manual steps.
- A server restart during the lobby phase drops the lobby; players join again by
  hand (D12, F-12).
- Stage 3 (several servers on one game) is not prepared beyond the shared database.
  Snapshots are bound to an instance (`game.instance_id`). Taking over a game on
  another server needs a lookup by game instead of by instance and concurrency
  control; the snapshot already has a `version` column. This goes into the report's
  outlook.

## 11. Left to the builder

- Exact base images (Temurin 25 JRE), Postgres 17 minor, image versions of the
  monitoring stack and Traefik v3 (pinned by digest).
- Final heap, memory and CPU limits and Traefik limits, from the Phase 0 gates.
- Dashboard contents, alert thresholds beyond the ones in `PLAN.md`.
- k6 script details (must speak the shared JSON protocol from `Labyrinth.Contracts`).

## 12. Changes after the review (28.11.)

| Review ID | Change in this document |
|---|---|
| B1 | D7: lobby untrusted, name + URI matching, open-connections signal; D15 fake lobby |
| B2 | §3 reconnect window; D13 healthcheck timing, CPU, stop grace; §6 client-visible SLO |
| B3 | §5.2 gate, slimmer staging, swap, k6 off ops, RAM request in M6 |
| B4 | D2 names `Team02 Prod/Staging` and lobby gate; Phase 1 recon reads the matching rule |
| M1 | D1 own network `team02-s2` 10.1.2.0/24; §5.1, §5.3 |
| M2 | D4 `replace_triggered_by` on rendered user data |
| M3 | D4 fail-closed mount; §9 |
| M4 | D13 host networking, ufw as single firewall; §5.3 host rules |
| M5 | D11 WebSocket probe; §6 SLI |
| M6 | D13 Traefik HTTP routers, ipStrategy, Tomcat caps; D7 load test from two laptops |
| M7 | D11 log limits; D12 log level, redaction, no client IPs, G-01 |
| M8 | D6 compliance mode, prune by version, restore from laptop, checksums; M2 step 7 |
| M9 | D10 environment secrets only, per-env deploy keys; M4 settings and branch ruleset |
| M10 | D7 recreate stopped instances; D13 autoscaler heals unhealthy; §7 |
| M11 | D5 role split, migration job |
| M12 | `PLAN.md` schedule, owners, cut list, report and demo tasks |
| data decisions (28.11.) | D12 data inventory: lobby not persisted, results 90 days, 24 h cleanup of orphaned snapshots; D6 dumps without snapshot rows, recovery targets; §10 Stage 3 note; Phase 0 build loop |
| code check (2nd pass) | §3.1 added; D13 per-IP limit 5; D14 JVM-wide lobby timeouts, no `-Xss`, conditional C1/CDS, measured metaspace; D15 `--hang`, tests off the shared lobby; §6 k6 plays real turns; Phase 0 note for Docker Desktop |
| minor | m1 snapshot policies in tofu; m2 ntfy template; m3 API rule check; m4 Grafana logins; m5 checksums; m6 fake lobby; m7 evidence scrubbing; m8 Dependabot/CodeQL branch; m11 no cosign; m13 `.env` persists; m15 burn rate + postmortem; m17 SLO scope; m18 `createBucket` first |
