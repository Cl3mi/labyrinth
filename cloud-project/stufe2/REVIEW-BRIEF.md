# Review brief: critical analysis of the Stage 2 plan

For a reviewer who has none of the earlier conversation. Read this first, then
the sources. Your job is to **challenge** `DESIGN.md` and `PLAN.md`, not to
implement them.

## 1. The project

- **Course:** "Advanced Cloud Project" (Cloud Application Project), Master
  Software Engineering, MCI, WS 2026/27. Supervisors and jury: Stefan Gschirr,
  Kristian Hasenjäger, Lukas Demetz. Team02 (5 people: Clemens, Romed, Thomas,
  Fabian, + 1).
- **The app:** "Das Verrückte Labyrinth", a multiplayer board game the team
  built two semesters ago. Java 25, Spring Boot 3.5.7, WebSocket `/game`.
  Modules `Labyrinth.Server`, `Labyrinth.Client` (JavaFX), `Labyrinth.Contracts`
  (shared JSON protocol, used by **all** groups' clients),
  `Labyrinth.ManagementClient` (talks to the shared lobby
  `https://mgmt.dvl.spalx.dev`, which is run by someone else and cannot change).
  One game per server process, so parallel games = parallel processes.
- **Repo:** `~/labyrinth` = `github.com/Cl3mi/labyrinth` (public), working
  branch **`cloud-project`**. Stage 2 docs live in `cloud-project/stufe2/`.
- **Course material:** `~/master/sem_3/cloud_project/`:
  - `Cluod Application Project WS2026.pdf`: assignment slides. Read with `pdftotext -layout`.
  - `transcript.txt`: kick-off lecture transcript in German, auto-generated and noisy.
  - `stufe_1/`: Stage 1 presentation.
  - `platform-docs/*.txt`: text copy of https://docs.cloud.dibse.at, fetched 2026-11-28. Read `platform.txt`, `automation.txt`, `object-storage.txt`, `network*.txt`, `vms.txt`, `rules.txt` and `decisions.txt`.

## 2. What the assignment asks

Eleven system goals:
1. elastic
2. performant
3. highly available
4. recoverable
5. secure
6. GDPR-compliant
7. controlled delivery (tested, staging → prod)
8. reproducible (IaC)
9. observable ("alarm before the complaint")
10. documented
11. cost-aware

Teams set **verifiable target values themselves** and prove them on the system.

The work is done in three stages ("best effort"):

- **Stage 1, "Run it in the Cloud"** (done, presented 26.11.): a game server on a CloudStack VM with controlled access.
- **Stage 2, "Engineer it for the Cloud"** (this review): containerized, deployed automatically, secured, monitored, with persistent storage. Covers goals 8, containers, 4, 5, 6, 7, 9, 2, 11 and SRE basics.
  - Report due **14.12.2026** (4–8 pages: goal achievement, decisions with reasons, architecture, verification with evidence, open points/reflection).
  - Presentation **17.12.2026**.
- **Stage 3, "Scale it"** (04.02.2027): multiple instances, load balancing, autoscaling, failure recovery, shared game state.

Grading:
- Reports 3 × 10 %, presentations 15 + 15 + 40 %. The presentation in front of the jury counts most.
- **On 04.02 other groups stress- and pen-test each system** through the shared protocol, probably with LLMs and our public source code.

The transcript stresses two points:
- IaC is required, because clicking things in the UI is not verifiable for the jury.
- No secrets in git, and only the necessary ports open.

## 3. The platform (from platform-docs)

- **Platform:** Apache CloudStack 4.23 at `cloud.dibse.at`, run by MCI IT on Hetzner, on **one physical server**.
- **Access:** project `team02`. VMs are only reachable over the NetBird VPN (laptops come from `10.98.0.0/16`). "Public" IPs are `172.16.20.0/24`, private to the platform.
- **Limits per team:** 7 VMs, 12 vCPU, 12 GB RAM (stopped VMs count), 16 volumes, 200 GB, 3 public IPs (every network takes one for source NAT), 1 VPC, 4 networks, 5 buckets / 50 GB.
- **Not available:** Kubernetes as a service, VM backups (snapshots only), security groups, a second copy of S3 data.
- **S3:** RustFS at `https://s3.cloud.dibse.at`, path-style, reachable from the internet. **One key pair per project.** Versioning and Object Lock are available.
- **OpenTofu:** recommended, with state in S3 using `use_lockfile`.
- **API keys:** personal, generated in the UI.
- **Prices:** STACKIT list prices via `quotaSummary`, for information only.
- **Network convention:** team02 should use `10.1.2.0/24`. Ours is `10.1.0.0/24`, a known deviation.
- **TLS:** `teamNN.app.dibse.at` with Let's Encrypt will come "later", once the lecturers enable it. There's a shared rate limit.
- **Rules:** port 25 is blocked, and no attack traffic toward the real internet.

## 4. Current state

- **Stage 1 runs on `team02-game-01`.**
  - Ubuntu 24.04, `s2.2c4g`, internal IP `10.1.0.158`, public `172.16.20.14`.
  - systemd template `labyrinth@N` provides 10 instances on ports 8082–8091, plus a Python autoscaler that keeps 2 instances free.
  - Firewall allows VPN only.
  - Persistence is H2 in-memory.
  - Full operations manual: `~/labyrinth/Team02 – Cloud-Infrastruktur Stufe 1.md`. Report: `cloud-project/project_report.md`.
  - Everything was created by hand with `cmk`/UI. Stage 1 already promised IaC with OpenTofu for Stage 2.
- **Persistence code already exists** (by Thomas, commits `af6551b`, `c01c601`, `8895c82`, `c815d11`):
  - Flyway migrations V1/V2 for game results and game snapshots, written via async JDBC.
  - Restore of a running game after a restart.
  - Postgres via `SPRING_DATASOURCE_*`, with Testcontainers tests.
  - It is not deployed yet (the default is H2 in-memory).
- **Branch `docker`** has an outdated Dockerfile (Java 24, misses ManagementClient).
- **`.github/workflows/ci.yml`** only tests on `main`.

## 5. Constraints set by the user (non-negotiable unless you show a strong reason)

- **Explainability first:** every change must be defensible in front of the jury.
- **Small, clean footprint:** the lecturers see CloudStack events and git history, so work locally first, with few `tofu apply` runs.
- **SSH rate limits are very low.** Minimise SSH sessions.
- **Stage 1 VM must never break.** It is the fallback. Stage 2 is built next to it and later replaces it.
- **IaC for everything possible.** Anything UI-only is a documented manual step.
- **Don't change game code / protocol.** The lobby interface is fixed. Robustness comes from the cloud configuration.
- **Track all code changes in `~/labyrinth`** on `cloud-project`, with docs saying what and why.
- **Resources are no concern** within the platform limits.
- **Alerts go to a private ntfy.sh topic.**
- **Player names must not be stored**, because nothing reads them.

## 6. Decisions already made (details in DESIGN.md §4)

| # | Decision |
|---|---|
| D1/D2 | New VMs in the existing network behind the same IP. Prod on ports 9082–9091. Cutover = stop the Stage 1 VM, rollback = start it. |
| D3/D5 | Separate staging VM with Postgres as a container. Dedicated DB VM for prod. 12 GB RAM used, exactly the limit. |
| D4 | cloud-init (immutable VMs) instead of Ansible. |
| D7 | `ops` VM with a GitHub self-hosted runner, manual approval before prod. |
| D10 | Secrets in GitHub Environment secrets. |
| D11 | Observability: Prometheus, Grafana, Loki, Alertmanager. |
| D13 | Traefik with per-IP limits. |

## 7. What to challenge (at least these, and anything else you find)

1. **Is this the strongest Stage 2 for the jury and the 04.02 competition?** Is anything over-engineered (hard to explain in 15 minutes) or missing (an obvious jury question without an answer)? Compare against the 11 goals and the Stage 2 list on the slides.
2. **RAM at exactly 12 GB.** Is it realistic (JVM per instance, monitoring stack on 2 GB, Postgres + 2 games on 1 GB)? What breaks first, and what's the better trade-off?
3. **Stage 1 safety.** Can anything in the plan still touch Stage 1? Consider:
   - the import of the network and IP
   - provider behaviour (`managed`, port ranges, rule ordering)
   - the plan guard's logic
   - firewall rules on the same IP
4. **Security:**
   - a self-hosted runner on a **public** repo
   - Docker bypassing ufw
   - the shared S3 key and Object Lock on RustFS
   - the Grafana login exposed to all VPN users
   - the deploy user in the `docker` group (root-equivalent)
   - one DB role for Flyway and runtime
   - cosign keyless verification on the runner
   - secrets as `.env` on hosts
5. **Robustness against other groups:**
   - Does per-IP limiting work through NetBird and the CloudStack VR?
   - Lobby squatting.
   - Message floods inside an open WebSocket (no code changes allowed).
   - Malformed input.
   - What could a group do with our public source?
6. **Testing and evidence:**
   - Are the tests actually executable (QEMU cloud-init boot, `tofu test` with mock provider, k6 speaking the protocol)?
   - Do the evidence files prove what the report will claim?
   - Are the SLOs measured honestly (load test on prod before cutover)?
7. **Feasibility in time:** today is 28.11., the report is due 14.12. What's the critical path, and what should be cut first?
8. **Platform assumptions to verify before relying on them:**
   - `createBucket` / `createSnapshotPolicy` via the API
   - `cloudstack_port_forward` port ranges
   - fixed `ip_address` on instances
   - RustFS Object Lock semantics
   - ntfy rendering Alertmanager JSON

## 8. Rules for the review session

- **Read-only.** No cloud API calls, no SSH, no `tofu apply`, no pushes, no GitHub settings changes. Reading public web docs (CloudStack, OpenTofu provider, Traefik, ntfy, RustFS, GitHub) is fine.
- **Output:** write `cloud-project/stufe2/REVIEW.md`:
  - findings ranked by severity (blocker / major / minor)
  - each finding with evidence (file:line or doc quote) and a concrete proposed change to DESIGN/PLAN
  - a short "what is good and should stay" section
- **Don't edit DESIGN.md or PLAN.md.** The user decides which findings to accept.
- **Commit** only `REVIEW.md`, only after the user agrees. Never push.
