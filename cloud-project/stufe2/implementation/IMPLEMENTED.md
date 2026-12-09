# What was implemented, where and why

One section per finished task of `../PLAN.md`, in plan order. Each task was built by
an implementer agent, checked by a reviewer agent and only committed with its tests
passing; the review findings, fixes and decisions behind each one are in
`progress.md`, the task's brief and report in `task-N-brief.md` / `task-N-report.md`,
and the measured results in `../evidence/INDEX.md`.

## 0 Build loop
- **What:** `tests/check.sh` runs every test that exists, level by level, and prints
  one PASS/FAIL line per check. On a failure it collects container states, logs and
  other debug data into `tests/out/<run>/`. Maven runs on JDK 25, in a pinned container
  if the laptop has another JDK. Tested: the 568 existing Java tests pass; a planted
  failing test turns the run red.
- **Where:** `tests/check.sh`, `tests/lib/common.sh`, `tests/lib/tools.sh`,
  `tests/levels/unit.sh`, `tests/debug/collect.sh`
- **Why:** one command for laptops and CI, so a red CI run can be reproduced locally.
  Every later task adds its tests here and is only committed when they pass. JDK 27
  breaks the server build (Lombok), so the loop pins JDK 25.

## 1 No player names
- **What:** a new migration (V3) drops `player_result.username`, and the game recorder
  no longer writes names. Running games still keep names in their snapshot, so players
  can reconnect. Tested: a migration test upgrades a database with a stored name from
  V2 to V3 and keeps the row; the recorder tests check the column is gone, on H2 and on
  Postgres.
- **Where:** `Labyrinth.Server`: `db/migration/V3__drop_player_username.sql`,
  `GameRecords.java`, `JdbcGameRecorder.java`, `GameService.java`; tests
  `MigrationUpgradeTest`, `AbstractGameRecorderTest`
- **Why:** names were written but never read; not storing them is the simplest data
  protection. Open: brackettz's OK (merge gate).

## 2 Health and metrics
- **What:** Spring Boot Actuator serves `/actuator/health/liveness`, `/readiness` and
  `/actuator/prometheus` on a separate internal port 8081, nothing else and nothing on
  the game port. Liveness doesn't depend on the database. Tests no longer register in
  the shared lobby. Tested: 6 HTTP tests, including liveness staying up with an
  unreachable database.
- **Where:** `Labyrinth.Server`: `pom.xml`, `application.properties`; test
  `ActuatorEndpointTest`
- **Why:** Docker restarts a container when liveness fails, and Prometheus needs
  metrics, without touching game code. Port 8081 is never published. A database outage
  must not restart running games.

## 3 Fake lobby
- **What:** a small Python stand-in for the shared lobby with the same API (list,
  register, heartbeat, delete) and JSON fields. Entries expire without heartbeats.
  Test modes: `--allow-inject` plants fake entries (spoofing tests), `--hang` accepts
  connections and never answers. Tested: 9 tests over real HTTP, and the real server
  jar registered, sent heartbeats and deregistered against it.
- **Where:** `tools/fake-lobby/`
- **Why:** all teams share one real lobby; no Stage 2 server registers there until it
  is proven safe (RC-01), so every local and CI test uses this fake.

## 4 Container image and smoke test
- **What:** multi-stage Dockerfile: non-root (uid 10001), read-only, healthcheck on
  liveness, class-data cache built at image time. `protocol_smoke.py` joins the lobby
  and, with `--game`, plays a 2-player game to game over. Spring Boot 3.5.16 and
  Tomcat 10.1.62 fix 7 critical CVEs; 2 Spring CVEs that need Spring Boot 4 are
  accepted until 31.01.2027 with a written reason. Measured: start to healthy 5.4 s at
  half a CPU (target < 12 s), 159 MiB peak memory per game container.
- **Where:** `Labyrinth.Server/Dockerfile`, `.dockerignore`, `.trivyignore.yaml`,
  `loadtest/smoke/`, `tests/gates/`, `tests/levels/image.sh`, `tests/lib/`
- **Why:** our client gives up reconnecting after about 15.5 s, so a crashed container
  must be back well before that; 10 containers must fit in the app VM's memory. The
  server's AI only plays for disconnected players, so in the test game player 2 leaves
  after its first move. The image defaults to a dead lobby address, so a plain
  `docker run` never registers in the shared lobby.

## 5 Lobby library and autoscaler
- **What:** `lobby.py` matches our instances only by exact name and exact URI; with
  duplicates the busiest entry wins. The autoscaler runs every 30 s: keeps 2 free
  instances (max 10), stops an instance only after 300 s with 0 open connections
  measured at Traefik, restarts containers that are unhealthy or paused for 30 s, and
  does nothing while a pause file exists. A missing or unreadable connection count
  counts as busy.
- **Where:** `deploy/lib/lobby.py`, `deploy/app/autoscaler/` (with the systemd units
  and tests)
- **Why:** the lobby has no login, so anyone can write fake entries; the autoscaler
  never stops anything with open connections. Healing uses Docker's own health signal,
  so it also works while the lobby is down.

## 6 App stack behind Traefik
- **What:** Traefik (host network) in front of up to 10 hardened game containers. Per
  source IP and port: at most 5 open connections and 5 new per second (burst 10).
  Access log without client IPs. Env files rendered per environment from
  `deploy/envs/*.json` plus secrets; `compose_audit.py` fails the build on published
  ports, socket mounts or missing hardening. Measured: idle players stay connected
  5 min; a crashed container is routable again in under 10 s.
- **Where:** `deploy/app/`, `deploy/envs/`, `deploy/scripts/render_env.py`,
  `deploy/local/`, `tests/security/compose_audit.py`, `tests/levels/stack.sh`
- **Why:** other teams will flood us during the presentation; per-IP limits keep one
  source from blocking everyone. Traefik finds containers by fixed addresses instead of
  the Docker socket, because a container with the socket could take over the host.

## 7 Database, cleanup, backups
- **What:** Postgres 17 with three roles: owner (migrations), app (rows only, no DDL),
  monitor. Migrations run as a separate job before the games. Nightly at 03:00:
  cleanup (results older than 90 days, games stuck for 24 h), then a dump without
  running-game rows, encrypted with age, uploaded to S3 with a 14-day compliance lock.
  Restore from a laptop: download, decrypt locally, restore in one transaction. Tested
  locally against an S3 stand-in: identical checksums after a round trip, a corrupted
  backup is refused before the database is touched, a locked backup can't be deleted.
- **Where:** `deploy/db/`, `tools/restore_from_laptop.sh`, `tools/db_fingerprint.sql`,
  `tests/db/`, `tests/backup/`
- **Why:** a compromised game container must not be able to drop tables; backups must
  survive a leaked S3 key; the decryption key never leaves a team laptop; Postgres
  refuses to start without its data disk.

## 8 Monitoring agents and log masking
- **What:** node-exporter, cAdvisor and Grafana Alloy on the VMs. Alloy drops stack
  traces, masks player names, reconnect tokens and VPN addresses before logs leave the
  VM, and limits each container to 50 lines/s. The test is built from every place in
  the server code that logs a player name and plays them with 8 hostile names; Loki
  must contain none of their words.
- **Where:** `deploy/agents/` (compose, `alloy/`, `rootfs_metrics.sh` + timer)
- **Why:** names must not end up in our log store. Residual risk: a name containing a
  line break can't be masked.

## 9 Ops stack: metrics, logs, alerts
- **What:** Prometheus (15 days), Loki (7 days), Grafana (personal logins), Alertmanager
  to ntfy, a blackbox probe doing a real WebSocket handshake through Traefik, and a
  lobby exporter. Availability SLI with burn-rate alerts for 99.5 %. Every alert has a
  firing and a silent test.
- **Where:** `deploy/ops/`, `deploy/scripts/render_targets.py`,
  `deploy/db/set_monitor_password.sh`, `tests/levels/full.sh`
- **Why:** we need to see outages before players do and prove the availability
  target. Lobby data is untrusted, so absurd entries are ignored.

## 10 End-to-end and fault tests
- **What:** the whole stack on one laptop, then one script per failure: container
  killed mid-game, database down mid-game and at start, lobby down or hanging, log
  flood, old snapshot, spoofed lobby entries, frozen container, server restart in the
  lobby, alert delivery, no names in Loki. Each has a control run that must fail.
  Results: a crashed game is routable again after a median 6–8 s (limit 12 s); a paused
  container is restarted after 31 s, a frozen one after 60 s (limit 90 s); a critical
  alert arrives in 90 s (limit 120 s). Bug found and fixed: a misspelled database
  timeout setting stopped containers from starting while the database was down.
- **Where:** `tests/faults/`, `tests/levels/faults.sh`; changes in
  `deploy/app/compose.yml`, the autoscaler, `alertmanager.yml`, the Prometheus rules
- **Why:** failures will happen during the presentation; each one must heal on its own
  and be visible. The full fault level takes about 50 min, so it runs before releases.

## 11 Load and abuse tests
- **What:** k6 scripts: `game.js` plays real turns and measures move-response time;
  `flood.js` opens 200 connections from one address; `malformed.js` sends invalid
  JSON, unknown types and a 1 MB message. Locally: p95 3 ms with 2 games (target
  < 200 ms); 5 of 200 flood connections accepted, other ports unaffected; bad input
  gets an error reply and the container stays up.
- **Where:** `loadtest/k6/`, `loadtest/README.md`
- **Why:** proves the latency target and the per-IP limit before other teams test them.
  Residual risk: no per-connection message rate limit.

## 12 Infrastructure as code
- **What:** OpenTofu for our own network (10.1.2.0/24), the VMs (ops, app-staging;
  db-prod and app-prod behind a switch), data disks with nightly snapshots, and the
  public firewall and port forwards (22, 3000, 9082–9091, 9182, only from the VPN).
  State encrypted and locked in S3. cloud-init sets up users with keys only, Docker,
  the host firewall, swap, security updates and the data disk. A plan guard refuses
  deletes, unapproved prod VM changes, unknown resource types and any Stage 1 ID.
  Tested without the cloud: tofu tests with a mocked provider, guard fixtures, every VM
  type booted in QEMU and checked.
- **Where:** `infra/`, `tests/boot/`, `tests/levels/boot.sh`, `tools/stage1-ids.txt`
- **Why:** reproducible and reviewable, and Stage 1 can't be touched by mistake. The
  data disk is only formatted when it is completely empty; a VM without its disk never
  starts Docker.

## 13 CI/CD pipelines and supply chain
- **What:** CI on every push and PR (unit tests, linters, secret scan, tofu, alert
  rules, compose audit, image build with smoke game and CVE gate). Delivery on pushes
  to `cloud-project`: build the image, deploy to staging by digest, verify, then prod
  (only once `deploy/envs/prod.json` is live; no manual approval, team decision).
  `deploy.sh` renders env files from GitHub secrets, migrates the database, activates
  the new config only after the image pulled, and replaces running games only once
  they are empty (or after 10 min). A host audit checks ports, file modes, SSH,
  firewall, non-root containers and the deployed image. Dependabot and CodeQL.
- **Where:** `.github/workflows/`, `.github/dependabot.yml`, `deploy/scripts/`,
  `tests/security/host_audit.sh`, `tests/levels/remote.sh`
- **Why:** deploys must be repeatable and never cut a running game. Cloud jobs run only
  on our own runner, only for pushes to `cloud-project`, never for PR code.

## 14 Read-only recon of Stage 1
- **What:** one read-only SSH session to the Stage 1 VM and an API snapshot of its VM
  and rules.
- **Where:** `../evidence/2026-12-02_RC-01.txt`, `../evidence/2026-12-02_I-05-baseline.json`,
  `infra/scripts/stage1_snapshot.sh`
- **Why:** the Stage 1 autoscaler matches lobby entries only by its own address, so it
  can't take Stage 2 entries (RC-01 pass); the snapshot proves Stage 1 unchanged around
  every apply.

## Handover preparation (08.–09.12.)
- **What:** team keys no longer rebuild VMs (`infra/scripts/team_users.sh` syncs users
  on running VMs); VM host keys live in `infra/known_hosts`
  (`collect_host_keys.sh`, ops fingerprint shown on the console login screen); the
  deploy pulls the image with the job token (package can stay private); prod deploy
  jobs gated on `live`; corrected runner registration; first team keys.
- **Where:** `infra/`, `deploy/scripts/`, `.github/workflows/delivery.yml`,
  `../HANDOVER.md`
- **Why:** the team continues without the repo owner; details in
  `task-handover-brief.md` and `task-handover-report.md`.
