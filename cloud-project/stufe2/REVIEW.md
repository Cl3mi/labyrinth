# Stufe 2 – Critical review of DESIGN.md and PLAN.md

Status: review, **applied** to `DESIGN.md` (see its §12) and `PLAN.md` on
2026-11-28, using the recommended option for every decision in §9 · fresh agent
session
Scope: `DESIGN.md` (D1–D14) and `PLAN.md` (Tasks 1–19) at `8677c9a`, checked against
`REVIEW-BRIEF.md`, the assignment slides, the kick-off transcript, the platform docs
(`~/master/sem_3/cloud_project/platform-docs/`, fetched 2026-11-28), the Stage 1 manual
and report, and the code on `cloud-project`.
Method: no cloud API, no SSH, no `tofu`. Public docs were read for the CloudStack
provider, Traefik, ntfy, RustFS and GitHub (sources in §6). Numbers marked
*estimate* are not measured.

Severity: **blocker** = makes a goal claim false or breaks something the jury or the
04.02 testers will see; fix before building the affected part. **major** = real risk
or a claim that does not hold; fix before the affected task. **minor** = improve when
touching it.

---

## 0. Verdict

The design is well reasoned and very well documented, and most of it should stay
(§8). Four problems would fail in ways that are visible, and all four are cheap to fix
now:

1. **B1.** The autoscaler and the rollout make destructive decisions based on the
   shared lobby, and anyone can write to it.
2. **B2.** Every container restart probably loses its players. Traefik only routes
   healthy containers, and Docker's default health interval (30 s) is longer than our
   client's reconnect window (≈15 s).
3. **B3.** The RAM budget doesn't fit as specified. Staging at 1 GB can't hold what
   the plan puts on it.
4. **B4.** The Stage 1 autoscaler may react to Stage 2's lobby entries. Stage 2 prod
   reuses Stage 1's old name `Team02 Cloud #N`.

Several planned checks would pass even if the system is wrong (§4.1). Fixing them is
the cheapest way to make the report's evidence trustworthy.

## 1. Overview

| ID | Sev | Finding | Change in one line |
|---|---|---|---|
| B1 | blocker | Autoscaler, rollout and alerts trust the unauthenticated lobby | Add local ground truth (open connections). Match by name + URI, and resolve duplicates conservatively |
| B2 | blocker | Restart is slower than the reconnect window (health interval, `cpus 0.5`) | Fast healthcheck, CPU limit 1.0, JVM start flags. The SLO is what the client actually sees |
| B3 | blocker | RAM: staging 1 GB and ops 2 GB don't fit, and memory is measured only in Task 9 | Memory gate on day 1, tuning via properties, slimmer staging, ask lecturers for RAM |
| B4 | blocker | Stage 2 names may match the Stage 1 autoscaler, and Phase 0 registers before the recon | Recon first, fake lobby for Phase 0, non-colliding names |
| M1 | major | Shared network/IP keeps the 10.1.0.0/24 deviation and creates the Stage 1 risk class | Own network 10.1.2.0/24 for Stage 2. Otherwise no `import`, only IDs |
| M2 | major | `user_data` changes stop/start the VM in place, so they aren't immutable | `replace_triggered_by`, plan guard blocks prod instance updates |
| M3 | major | Data volume may not re-attach after VM replace, leaving Postgres starting empty | Fail closed on a missing mount, drill with negative case |
| M4 | major | Docker bypasses ufw for 5432 and the exporters (PLAN's own rules) | Host networking for DB and exporters, or DOCKER-USER rules. Test L4 and L7 |
| M5 | major | TCP probes hit Traefik, not the game, so the availability SLI can't fail | WebSocket-handshake probe (101) on running instances |
| M6 | major | Per-IP limit: 4/port = a full game, "20 per IP" is unsupported, TCP has no access log, readTimeout unclear | Phase 0 spike on TCP vs HTTP routers. Tomcat caps via properties. Load test from ≥2 IPs |
| M7 | major | Logs: stack trace per malformed message, 29 log lines with player names, IPs | Log level, Alloy redaction and limits, Loki limits, new GDPR test |
| M8 | major | Object Lock governance mode doesn't stop the project key, and the R-03 expectation is wrong | Compliance mode, test locally with RustFS, delete by version ID |
| M9 | major | Self-hosted runner on a public repo, and deploy key plus ops secrets are repo secrets | Per-env keys as environment secrets, `from=` restriction, branch protection |
| M10 | major | `compose start` revives old images, and hung containers are never restarted | `up -d --no-deps`, recreate stopped instances, autoscaler heals unhealthy |
| M11 | major | One DB role (DDL) in every game container, and Flyway at startup causes a crash loop | Flyway as a pipeline job, DML-only runtime role (config only) |
| M12 | major | Time: prod needed by 07.12. for 7-day data, no owners, report and demo not tasks | Critical path, owners per stream, cut list (§7) |
| m1–m18 | minor | see §5 | |

---

## 2. Blockers

### B1 – The lobby is an unauthenticated control input

**Problem.** The autoscaler (stops instances after 300 s idle), the rollout drain
(restarts `LOBBY`/0 instances first), the lobby-exporter and the alerts all read state
from `GET /servers`. The lobby API has no authentication. Anyone can `POST`, `PUT
/servers/{id}` and `DELETE`, and the IDs are public in `GET /servers`.

Our source is public, so another group can learn our name scheme. They can then
overwrite our in-game entry with `LOBBY`/0 players faster than our 1 s heartbeat. Or
they can register a second entry with the same name and URI. After 300 s our own
autoscaler stops a container that has a running game, and the rollout would restart
it immediately. This is worse than lobby squatting: **our automation kills our own
games.**

**Evidence.**
- `Labyrinth.ManagementClient/src/main/resources/management-api.yml`: `paths:` (l. 26)
  and `components:` (l. 133) have no `securitySchemes` or `security`.
- `ServerRegistrationService.java`: heartbeat `@Scheduled(fixedRate = 1000)`.
- PLAN Task 4 l. 137 (matching "by name prefix") and Task 12 l. 251
  (`rollout.decide_next`, LOBBY/0 first).
- DESIGN D7 l. 139–143.

**Change.**
- **Local, unforgeable signal.** Traefik exposes `traefik_open_connections{entrypoint,
  protocol}`. With one entry point per game port, that gives a count per instance. An
  instance may be stopped or force-restarted only if the lobby says idle **and** it
  had 0 open connections during the whole idle window. Without Traefik metrics, use
  `ss -Htn state established '( sport = :PORT )'` in Traefik's network namespace. The
  rollout uses the same rule, and its 10-min fallback stays.
- **Matching.** Match entries by exact name **and** exact URI `ws://<ip>:<port>`. If
  several entries match one instance, the busiest one wins.
- **Threat model.** Add a row for "lobby spoofing / deletion". In the report, say that
  lobby data is treated as untrusted.
- **Unit tests:**
  - `test_spoofed_idle_entry_does_not_stop_busy_instance`
  - `test_duplicate_entries_busiest_wins`
  - `test_open_connections_block_stop`
  - the same three for `rollout.decide_next`
- **Fault test.** Add F-07 against a local fake lobby (§4.2).

### B2 – Restart is slower than the reconnect window

**Problem.** The claim "same game continues after a crash" (SLO table, Review Focus 2)
only works if the client reconnects in time. Our client makes 5 attempts with
1/2/4/8 s backoff. The last automatic attempt is about 15.5 s after the disconnect,
then it shows a dialog. The server assumes about 30 s, then converts the player to AI.
Three things push the restart beyond that window:

1. **Health interval.** Traefik's Docker provider skips containers whose health is
   `starting` or `unhealthy`. PLAN sets a `HEALTHCHECK` without an interval, so
   Docker's default applies: the first check runs 30 s after start. Until then the
   game isn't routable.
2. **CPU limit.** `cpus 0.5` slows the Spring Boot start. Stage 1 measured 7.8 s to
   lobby with a full CPU, H2, no Flyway and no Actuator.
3. **Rollback.** A `--no-drain` rollback restarts 10 JVMs at once on 2 vCPU.

The behaviour of other groups' clients is unknown. The SLO can only be claimed for
our own client.

**Evidence.**
- `Labyrinth.Client/.../ReconnectionManager.java:33–34` (5 attempts, base 1 s,
  doubling).
- `JdbcGameRecorder.java:138` ("clients stop reconnecting after about 30 s").
- `ConnectionCleanupService.java` (30 s, then AI).
- `project_report.md:176` (7.8 s).
- PLAN l. 124 (HEALTHCHECK, no interval) and l. 26 (`cpus 0.5`).
- Traefik docker provider option `allowEmptyServices` (default false, meaning
  unhealthy containers are excluded). Traefik issue #7732 ("Filtering unhealthy or
  starting container", working as intended).

**Change.**
- **Healthcheck.** Use `interval 5s, timeout 2s, start_period 60s, start_interval 1s`.
  `start_interval` needs Docker Engine ≥ 25.
- **CPU.** Raise the limit to `cpus: 1.0`. Limits are ceilings, so 10 × 1.0 on 2 vCPU
  is fine.
- **JVM flags.** Use `-XX:TieredStopAtLevel=1 -XX:+UseSerialGC`, and optionally CDS
  (`-XX:+AutoCreateSharedArchive -XX:SharedArchiveFile=/tmp/app.jsa`). This is config
  only, so measure the effect.
- **SLO wording.** "The real client reconnects automatically (no dialog) and continues
  the same game." Target < 12 s, to keep a margin to 15.5 s. Measure from kill to the
  first successful WebSocket handshake **through Traefik**.
- **Rollback.** Restart in batches of 2, not all at once.
- **Shutdown.** Set `stop_grace_period: 30s`. The recorder waits up to 10 s for queued
  writes (`JdbcGameRecorder.shutdown`), and the server unregisters from the lobby in
  `@PreDestroy`. Docker's default SIGKILL after 10 s can cut off both, leaving lost
  results and ghost lobby entries.

### B3 – The RAM budget does not fit

**Problem.** §5.2 adds up to exactly 12 GB with no headroom, and the contents per VM
don't fit:

| VM | What the plan puts there | RSS *estimate* | RAM |
|---|---|---|---|
| app-staging | 2 game containers (limit 300 MB each), Postgres, Traefik, node-exporter, cAdvisor, Alloy, dockerd/containerd, Ubuntu | ≈ 1.2–1.5 GB | 1 GB |
| ops | runner listener + job worker, k6 during tests, Prometheus, Grafana, Loki, Alertmanager, blackbox, lobby-exporter, agents, dockerd, Ubuntu | ≈ 1.6–2.3 GB | 2 GB |
| db-prod | Postgres with up to 100 backends (10 instances × Hikari default pool of 10), exporter, agents, Ubuntu | backends alone are several hundred MB | 1 GB |
| app-prod | 10 × 300 MB + Traefik + agents + dockerd + Ubuntu | ≈ 3.5–3.9 GB | 4 GB |

Staging fails first and can't run the plan at all. Next is ops during k6 runs: the
OOM killer would hit the monitoring exactly while the SLO test is being watched. Then
db-prod's connections. Memory is first measured in Task 9 Step 8 (PLAN l. 207), after
everything has been built.

**Change.**
1. **New Task 0, memory gate on day 1.** Run the real image with the planned limits
   and record peak RSS idle and in game. Run the staging profile in a 1 GB QEMU VM;
   the boot-test tooling from Task 11 can do that. Choose the offerings before writing
   IaC.
2. **Reductions via configuration** (no code):
   - `SPRING_DATASOURCE_HIKARI_MAXIMUM_POOL_SIZE=2` (one writer thread)
   - `SPRING_DATASOURCE_HIKARI_CONNECTION_TIMEOUT=5000`
   - `SERVER_TOMCAT_THREADS_MAX=20`
   - JVM: `-XX:+UseSerialGC -Xss512k -XX:ReservedCodeCacheSize=32m
     -XX:MaxMetaspaceSize=128m -XX:+ExitOnOutOfMemoryError`
   - Postgres: `max_connections=40`
3. **Staging slimmed down.** Run 1 game container + Postgres + Traefik + node-exporter
   only. Add a 1–2 GB swap file on app-staging and db-prod as an OOM safety net (not
   on app-prod).
4. **k6 off ops.** Run the load generator from laptops (also needed for M6).
5. **Ask the lecturers** in the M6 mail for a temporary RAM increase while Stage 1 is
   kept as fallback. They raised the vCPU and VM limits on 12.11. (`news.txt`). RAM
   stayed at 12 GB then, so the answer may be no, but asking costs nothing.
6. **If the gate fails anyway**, either:
   - (a) run prod Postgres as a container on app-prod until Stage 3 frees Stage 1's
     4 GB, or
   - (b) downscale the *stopped* Stage 1 VM at cutover (e.g. `s2.1c1g` with 2
     instances as fallback). This changes Stage 1 and needs the team's explicit OK.

### B4 – Stage 1's autoscaler may react to Stage 2's lobby names

**Problem.** Stage 2 prod registers as `Team02 Cloud #N`. That's exactly the name Stage
1 used before 11.11. Nobody outside the VM has seen how the Stage 1 autoscaler matches
lobby entries; the script only exists on the VM.

If it matches the prefix `Team02 Cloud` or only `#N`, Stage 2 entries make it miscount
free instances, or stop a Stage 1 instance that has players. That would break "Stage 1
must never break" without touching Stage 1. Phase 0 (Task 9 Step 1) also registers
`Team02 Local #1` in the real lobby *before* the recon in Task 13 reads the script.

**Evidence.**
- Stage 1 manual l. 287: "die Lobby zeigt „Team02 Cloud #1" bis „#10" (damals noch
  ohne „/ Autoscale")"; also l. 326.
- DESIGN §5.4.
- PLAN l. 200 (Task 9) and l. 269 (Task 13).

**Change.**
- **Recon first.** Do the read-only recon of the autoscaler before anything registers
  in the real lobby. Add a step to Task 13: "the Stage 1 autoscaler ignores entries
  named `<Stage 2 names>`", with the matching code line as evidence.
- **Fake lobby for Phase 0.** Keep Phase 0 entirely off the real lobby with a local
  stub of `management-api.yml` (4 endpoints). The stub also enables the spoofing tests
  (B1) and makes local tests hermetic.
- **Names.** Pick Stage 2 names that can't match plausible Stage 1 patterns, e.g.
  `Team02 Prod #N` and `Team02 Staging #N`.

---

## 3. Major

### M1 – Give Stage 2 its own network (revisit D1)

**Problem.**
- **Convention.** D1 (C) puts four new VMs into `team02-net` (10.1.0.0/24). The
  platform docs say such networks count as a deviation and "fallen bei der Prüfung
  auf"; team02's range is 10.1.2.0/24. Stage 2 would carry the deviation into four
  more VMs and into Stage 3.
- **Shared IP.** Sharing one public IP with Stage 1 creates the whole class of risks
  the plan then has to guard against: imports, `managed`, plan guard, rule overlap.
- **Contradiction.** DESIGN §7 says `network.tf` is "import ... data only". PLAN Task
  11 says `import` blocks plus `prevent_destroy`. An import makes tofu *own* Stage 1's
  network and IP, and any attribute mismatch shows up as an update or a replacement.

**Evidence.**
- `network.txt` ("Ohne Angabe vergibt CloudStack 10.1.0.0/24, das zählt als
  Abweichung").
- `network_deep-dive.txt` ("Solche Netze fallen bei der Prüfung auf").
- `network_vpc.txt` (gateway and netmask can't be changed later).
- DESIGN l. 65, 71–77, 310 and PLAN l. 229.

**Change (recommended).**
- **New network.** Create the isolated network `team02-s2` with 10.1.2.0/24 and the
  offering "isolated-internet", by tofu.
- **Own public IP.** It comes with its own source-NAT IP: 2 of 3 public IPs and 2 of 4
  networks, +3.11 €/month. All Stage 2 rules live on that IP.
- **Stage 1 untouched.** Stage 1 keeps its network, IP and rules, and tofu never
  references them.
- **Same cutover.** Cutover and rollback stay as they are: clients use the lobby, so
  you stop or start the Stage 1 VM. Stage 3 deletes the old network.
- **Jury story.** "Everything of Stage 2 is code. Stage 1 is a separate, untouched
  island."
- **To confirm after creation:** the second virtual router is a system VM and should
  not count against the team's VM and RAM limits.

**If D1 stays:**
- **No imports.** Drop the `import` blocks and pass the network ID and IP ID as
  variables. The provider has no `cloudstack_network` data source;
  `data "cloudstack_ipaddress"` exists.
- **Evidence.** Add I-05 (§4.2), an API diff of Stage 1's rules before and after every
  apply.

The provider itself is safe here. It always creates port forwards with
`openfirewall=false`, and with `managed=false` it ignores rules it doesn't know
(source read, see §6).

### M2 – cloud-init changes stop and start VMs in place

**Problem.** D4 says "a config change replaces the VM". With `cloudstack/cloudstack`,
`user_data` is updated *in place*: the provider stops the VM, updates the user data
and starts it again. cloud-init runs most modules only once per instance, so the new
config is largely not applied. Prod is restarted (all games aborted) by an apply that
`plan_guard.sh` allows, because `update` of `cloudstack_instance.vm` is permitted.

**Evidence.**
- Provider `resource_cloudstack_instance.go`, Update ("Attributes that require reboot
  to update": `StopVirtualMachine` → `UpdateVirtualMachine` → `StartVirtualMachine`).
- DESIGN l. 98–102 and PLAN l. 234.

**Change.**
- **Visible replacement.** Add `lifecycle { replace_triggered_by =
  [terraform_data.user_data[each.key]] }`, where `terraform_data` holds the
  `sha256(...)` of the rendered template. A change then shows up as a replacement.
- **Plan guard.** Any update or replacement of a prod instance requires
  `ALLOW_PROD_VM=<address>`.
- **tofu test case.** "Changing `app.yaml.tftpl` plans a replacement, not an update."

### M3 – The data volume after a VM replacement

**Problem.** The replace drill (I-03) assumes the data disk follows the new VM. The
provider's `cloudstack_disk` has a `virtual_machine_id` that isn't ForceNew. But its
Update checks `HasChange("virtual_machine")`, a key that doesn't exist, so a new VM ID
may not re-attach the disk. This is from reading the source, not from a run.
CloudStack detaches data disks when a VM is destroyed.

If the new VM boots without the disk, the failure is silent:
1. "Format only if empty" finds no disk.
2. `/srv/data` is then a plain directory on the root disk.
3. Postgres initialises an **empty** database and Flyway migrates it.
4. Everything looks healthy, with no data.

The plan guard's allowlist also names `cloudstack_attach_volume.*`, but that resource
doesn't exist in the provider.

**Evidence.** Provider `resource_cloudstack_disk.go` (Update); PLAN l. 232 and 234.

**Change.**
- **Fail closed.** Docker and compose units get `RequiresMountsFor=/srv/data`, with no
  `nofail`. A marker file `/srv/data/.team02-<role>` is written when the volume is
  first formatted, and the DB start and backup scripts refuse to run without it.
- **Drill both cases.** Re-attach works (data present, checksums equal), and a VM
  without the disk doesn't start Postgres (F-10).
- **If re-attach doesn't work,** add a documented `cmk attach volume` step to the
  runbook. Never use `replace_triggered_by` on the disk, because that destroys it.
- **Allowlist.** Remove `cloudstack_attach_volume.*` from the guard.

### M4 – Docker bypasses ufw, including the plan's own rules

**Problem.** The Global Constraints say "never rely on ufw alone for a container
port". Yet Task 11's cloud-init does exactly that: `db-prod 5432 from 10.1.0.20` and
`exporters from 10.1.0.10`. Docker's DNAT and FORWARD rules run before ufw. So a
Postgres published on `10.1.0.21:5432` and exporters on `10.1.0.x` are reachable from
every VM in the network, including app-staging and the Stage 1 VM.

pg_hba then rejects at login. So S-16 "`nc -z 10.1.0.21 5432` from app-staging →
refused" fails, because the TCP connect succeeds.

**Evidence.** PLAN l. 34, 161, 232 and 302.

**Change.**
- **Host networking.** Run Postgres, node-exporter and postgres-exporter with
  `network_mode: host`. ufw then applies, which is easy to explain.
- **Or `DOCKER-USER` rules** from cloud-init.
- **cAdvisor.** Filter it in `DOCKER-USER`, or drop it on the 1 GB VMs.
- **Test both layers.** L4: connecting from a non-allowed VM times out. L7: a Postgres
  login from a non-allowed host is rejected.

### M5 – The probes measure Traefik, not the game

**Problem.**
- **Probes can't fail.** Traefik accepts the TCP connection on each entry point
  whether or not the game container behind it is up. A blackbox TCP probe on
  9082–9091 succeeds while the game is down, so `GameInstanceDown` never fires and
  `avg_over_time(probe_success[7d])` is ≈100 % by construction.
- **False alarms.** Ports of containers the autoscaler has stopped fail the probe
  although nothing is wrong.
- **Hairpin.** Probes from ops to `172.16.20.14` need hairpin NAT on the virtual
  router. That isn't documented for the platform, and there's a CloudStack report of
  it not working (#3763).

**Evidence.** PLAN l. 185 (TCP probe), l. 309 (SLI); DESIGN §6.

**Change.**
- **Probe at the game level.** Use a blackbox `http` module that performs a WebSocket
  handshake on `/game`: `Connection: Upgrade`, `Upgrade: websocket`,
  `Sec-WebSocket-Version: 13`, a `Sec-WebSocket-Key`, and `valid_status_codes: [101]`.
  Point it at `10.1.0.20:<port>` (or 10.1.2.x after M1), which goes through Traefik.
- **Running instances only.** Probe only running instances; the autoscaler writes the
  target list as a textfile.
- **Report SLI.** "Share of 30 s intervals in which at least one prod instance was
  listed as `LOBBY` and passed the handshake." That is what a player experiences.
- **Name the path.** Say which path is measured: internal, not via the virtual router
  and firewall. Add an external probe from a laptop during measurement windows, or
  state the gap.
- **Keep O-01.** Stopping a game container must make the probe fail and fire the
  alert. That's the test that catches this problem.

### M6 – Per-IP limits, Traefik timeouts and the load test

**Problem.**
- **One IP fills everything.** `inFlightConn.amount=4` per IP per port is one full
  game, so one laptop can still fill all 10 games. Squatting isn't reduced.
- **"20 total per IP" is unsupported.** DESIGN §11 l. 479 assumes it, but the Traefik
  docs don't say whether a middleware referenced by several routers shares its
  counter. Test it or drop it.
- **The SLO test collides with the limit.** It runs 40 VUs. From one IP, or through
  hairpin NAT (one address), a 20-per-IP cap blocks our own measurement.
- **S-03 can't be done as written.** It needs "Traefik access log `ClientHost`", but
  Traefik's access log covers HTTP routers only; TCP routers produce none (open PR
  traefik#11998).
- **readTimeout may cut idle players.** Entry point `readTimeout` defaults to 60 s in
  v3. The docs don't say whether it closes idle long-lived TCP connections, such as a
  player waiting in the lobby, and users report TCP drops. PLAN wants to set it
  "against half-open connections", which could disconnect real players.

**Evidence.** Traefik docs (InFlightConn, entrypoints), community threads; PLAN
l. 149, 216–217, 289; DESIGN l. 180–188, 479.

**Change.** Decide TCP vs HTTP routers in a 1-hour Phase 0 spike.
- **HTTP routers (recommended).** WebSocket is an HTTP upgrade, so they work.
  - Limits: `inFlightReq` with an explicit `sourceCriterion.ipStrategy` (its default
    criterion isn't the client IP), plus `rateLimit` per IP on handshakes.
  - Only allow the path `/game`.
  - The access log works, with `ClientHost` dropped except during S-03.
- **If TCP stays,** check source IPs on app-staging with `conntrack -L -p tcp --dport
  <port>` or `ss -tn` instead of the access log.
- **Phase 0 tests either way:**
  - an idle client stays connected for 5 min through Traefik (F-09)
  - is the limit counter per router or global (S-19)?
- **Hard caps per container,** no proxy needed: `SERVER_TOMCAT_MAX_CONNECTIONS=32`,
  `SERVER_TOMCAT_ACCEPT_COUNT=10` and `SERVER_TOMCAT_THREADS_MAX=20` (Spring Boot
  properties).
- **Choose the limit for 04.02** after a real-client test. Stage 1 played 3 clients
  from one laptop, so 2 per port may be too strict.
- **Load test from laptops.** Run the SLO test from ≥2 laptops on the VPN (real path,
  real IPs), not from ops. Write the source IPs into the evidence, redacted.

### M7 – Logs as a flood vector and a data-protection gap

**Problem.**
- **Flood vector.** Every malformed message ends in `catch (Exception ex)` followed by
  `log.error(..., ex)`, a full stack trace each time. One script can produce MB/s of
  logs, which Alloy ships to Loki on ops. The ops data disk (20 GB, shared with
  Prometheus) can fill within hours, and monitoring dies first (*estimate*: depends on
  Loki's ingestion limits). F-05 only checks the app VM's disk.
- **Player names.** 29 log statements write them at INFO, WARN or ERROR, e.g.
  `ConnectionCleanupService.java:51`, `TurnController`, `MovementManager` and the AI.
  With Loki retaining 14 days, names are stored for 14 days. D12 says names only
  exist in `player_result` and that V3 removes them, so the report would state
  something false.
- **IP addresses.** The transcript says IP addresses must not simply be stored ("IP-Adressen
  darf man nicht so speichern"). Traefik access logs with `ClientHost` would put
  NetBird IPs into Loki, and those link to a student's account.

**Evidence.**
- `GameWebSocketHandler.java:87–88` and `CommandMessageParser.java:34, 41` (Jackson
  and `valueOf` throw on bad input).
- `grep -c 'log.*getUsername'` = 29.
- DESIGN l. 171–176; PLAN l. 30, 174, 207.

**Change.**
- **Log level.** Set `LOGGING_LEVEL_LABYRINTH_SERVER=WARN` in prod (env, no code).
- **Alloy pipeline:**
  - drop stack-trace continuation lines
  - mask the name patterns (`[Pp]layer \S+`, `AI \S+`, `player: \S+`)
  - `stage.limit` per stream (e.g. 50 lines/s)
  - drop client IPs
- **Loki.** Set ingestion limits per tenant and per stream, and `retention_period`
  7 d.
- **Prometheus.** Set `--storage.tsdb.retention.size`, with size-limited directories
  or separate volumes (9 of 16 volumes used).
- **F-05 extended.** 1000 malformed messages/s for 5 min: the container stays healthy,
  ops disk growth is bounded (put a number on it), and Prometheus keeps scraping.
- **G-01, new.** Query Loki for the test players' names and for `10\.98\.`: 0 hits.
  This is the evidence for goal 6.
- **DATENSCHUTZ.** Describe the logs honestly: what remains, purpose and retention.

### M8 – Object Lock doesn't protect against a leaked project key

**Problem.**
- **Governance mode can be bypassed** by anyone with `s3:BypassGovernanceRetention`.
  The per-project key is the owner key and presumably has that right.
- **R-03's expectation is wrong.** On a versioned bucket, a plain `DELETE` without a
  version ID *succeeds* and creates a delete marker. So R-03 "delete → refused" would
  fail, or be misread.
- **Retention needs the API.** The CloudStack dialog probably only has an on/off
  switch, so the default retention has to be set via the S3 API.
- **Cleanup does nothing.** The 14-day cleanup in `backup.sh` only creates delete
  markers.

**Evidence.**
- RustFS docs: compliance mode means "no one (including the root user) can delete
  objects during the object retention period". The RustFS docs don't cover a
  governance bypass.
- Generic S3 behaviour (e.g. OVHcloud docs): bypass via permission; a plain DELETE
  returns 200.
- DESIGN l. 374; PLAN l. 29, 162, 290.

**Change.**
- **Compliance mode** with 14 days default retention. The dumps are small and the
  10 GB quota is ample. Set it with `aws s3api put-object-lock-configuration` and save
  `get-object-lock-configuration` as evidence.
- **Test locally first.** RustFS is open source and runs as a container, so Phase 0
  can test the lock semantics without the cloud (S-18).
- **Real tests:**
  - `delete-object --version-id <v>` → AccessDenied
  - the same with `--bypass-governance-retention` → AccessDenied
- **Restore drill.** Don't send the age private key to a VM, not even via stdin (PLAN
  l. 290 vs. l. 33). Decrypt on the laptop and stream instead:
  `age -d -i key x.age | ssh … 'docker exec -i postgres pg_restore …'`.

### M9 – Self-hosted runner on a public repo

**Problem.**
- **Guidance.** GitHub's docs and the OWASP cheat sheet advise against self-hosted
  runners on public repos.
- **Guards don't help.** The `if:` guards in our workflows don't stop a fork PR,
  because a fork PR brings its own workflow file. The real control is the fork
  approval setting (M4b), plus maintainers not clicking "Approve and run".
- **Blast radius is total.** `ops.yml` runs `docker compose` on ops, so the runner
  user needs Docker access (= root on ops). `DEPLOY_SSH_KEY` reaches `deploy` (group
  `docker` = root) on every VM.
- **Repo-wide secrets.** `DEPLOY_SSH_KEY`, `NTFY_TOPIC` and `GRAFANA_ADMIN_PASSWORD`
  are planned as *repository* secrets. Every workflow run on any branch a collaborator
  pushes can read them, not only the protected environments.

**Evidence.** DESIGN l. 399–402 (M4 step 3); PLAN l. 37, 252, 274; OWASP GitHub
Actions Security Cheat Sheet ("never use self-hosted runners with public
repositories").

**Change** (keep the runner, harden it, and say so in the report):
- **Per-environment keys.** One deploy key per environment (`staging`, `production`,
  new `ops`), stored only as environment secrets. In `authorized_keys`:
  `from="10.1.0.10",no-agent-forwarding,no-port-forwarding,no-pty`.
- **Runner without Docker.** Deploy ops through the same `deploy` path, so the runner
  user itself needs no Docker group.
- **Branch protection on `cloud-project`.** Require PRs and passing checks, plus 1
  review if the team accepts the friction. This is also evidence for goal 7.
- **Settings.** Already planned: fork approval for all outside collaborators and
  read-only default permissions. Add: "Allow GitHub Actions to create and approve pull
  requests" off.
- **Residual risk in the report.** "A maintainer approving a malicious fork PR gets
  code run as root on our VMs." Accepted because no other path into the network
  exists: NetBird is SSO-only and GitHub-hosted runners can't reach the VMs.
- **Not recommended for 14.12.** A pull-based deploy on ops would avoid the runner
  entirely, but it means more custom code that's harder to explain.

### M10 – Deploys vs the autoscaler: old images and hung containers

**Problem.**
- **Old images come back.** The autoscaler uses `docker compose start game-N`, which
  restarts the *existing* container with its old image and env. After a deploy, every
  instance the autoscaler had stopped comes back on the previous release. That means
  mixed versions in prod and an incomplete rollback.
- **Dependencies start too.** `docker compose up -d <service>` starts its
  dependencies, so a `depends_on` from `traefik` to the games would start all 10.
- **Hung containers stay hung.** Docker only restarts *exited* containers, not
  unhealthy ones. A hung JVM stays "unhealthy" forever: Traefik stops routing (good),
  but the instance is lost. The Stage 1 report already names this gap: "Ein hängender
  Prozess ohne Absturz wird nicht erkannt".

**Evidence.** PLAN l. 137, 250–251; `project_report.md:176`.

**Change.**
- **Recreate on start.** The autoscaler starts instances with `docker compose up -d
  --no-deps game-N`, which recreates the container when the image or env changed. The
  rollout also recreates stopped instances (`up -d --no-start --no-deps`).
- **Audit.** `host_audit.sh` checks that every game container, running or stopped,
  uses the deployed digest (D-03).
- **Healing.** The autoscaler restarts containers that are unhealthy for more than
  60 s, with a unit test and F-08 (`docker pause game-3`).
  `-XX:+ExitOnOutOfMemoryError` covers the OOM hang.

### M11 – One DB role for DDL and runtime, and Flyway at startup

**Problem.**
- **Owner credentials everywhere.** Every game container holds the schema owner's
  credentials, because Flyway runs DDL at startup. A compromised container can drop
  all tables.
- **Crash loop.** Flyway at startup is also what causes the crash loop in F-03.

**Change** (configuration only, no Java change):
- **Game containers** get `SPRING_FLYWAY_ENABLED=false` and a runtime role with
  `SELECT, INSERT, UPDATE, DELETE` on the three tables only.
- **Migrations** run as a one-shot pipeline job with a pinned `flyway/flyway` image,
  the repo's `db/migration` directory and the owner role from its own secret, before
  the rollout.
- **F-03 changes.** With the DB down, a container start then waits in
  `takeOverRunningGame` (`JdbcGameRecorder.java:116`, bounded by the Hikari timeout,
  see B3) and starts without restore instead of crash-looping. F-03 verifies that
  path.
- **Trade-off:** one more pipeline step. Worth it, because it improves both security
  and availability.

### M12 – Feasibility in time

**Problem.**
- **Little time.** Today is Saturday 28.11.; the report is due Monday 14.12.
- **7-day window.** The availability SLO needs 7 days of prod data before the report,
  so prod must be live by **Monday 07.12.**. That leaves about 8 working days for
  Phase 0 (12 tasks) and the bootstrap.
- **No owners.** The plan has no owners and no dates. It's written for one agent
  working sequentially, but the team has 5 people.
- **Missing tasks.** The report (4–8 pages, German) and the 15-minute presentation
  with a demo aren't tasks. The presentation counts 15 %, the report 10 %.
- **Tooling cost.** It needs 17 local tools. Some items are expensive with little
  value for the jury: QEMU boot tests, cosign/SBOM, `tofu test` mocks, `act`.

**Change.** See the critical path and cut list in §7. Add **Task 20 "Report"** (draft
10.12., final 13.12.) and **Task 21 "Demo script + recorded fallback"** (rehearsal
16.12.). The recorded fallback covers a VPN or platform failure during the
presentation.

---

## 4. Testing and evidence

### 4.1 Tests that cannot fail as written

| Plan test | Why it passes (or fails) regardless of the system | Replace with |
|---|---|---|
| `GameInstanceDown`, A-01 (TCP probe) | Traefik accepts TCP even when the backend is down | WebSocket-handshake probe (M5) |
| S-13 nmap from the VPN | The VPN is inside both `10.98.0.0/16` and `0.0.0.0/0`, so it can't see a too-wide rule | Plus an API listing of the exact (port, CIDR) set (m3) |
| R-03 "delete → refused" | On a versioned bucket a plain DELETE succeeds | Delete by version ID, and with the bypass header (M8) |
| S-16 `nc -z` to 5432 "refused" | Fails for the wrong reason, since Docker bypasses ufw | L4 and L7 tests after M4 (S-17) |
| F-05 log flood, app disk only | Log rotation bounds the app VM; the damage happens on ops | Measure the ops disk and Prometheus as well (M7) |
| S-03 access log `ClientHost` | TCP routers have no access log | conntrack/ss, or HTTP routers (M6) |
| Restore "counts match" | Counts can match while the content differs | Per-table checksums (m5) |
| `tofu test` `managed == false` | Proves the config, not what happened to Stage 1 | Keep it, plus I-05 (API diff of Stage 1 before and after each apply) |

### 4.2 New or changed tests

| ID | What | Pass criterion | Where |
|---|---|---|---|
| M-00 | Memory gate (B3): real image, planned limits, idle and in game; staging profile in a 1 GB VM | Peak RSS × count + overhead < 85 % of VM RAM | local, day 1 |
| F-01* | Kill a game container mid-game, real client connected (B2) | Client reconnects automatically (no dialog), same game; time < 12 s; 3 runs at the planned CPU limit | local, staging |
| F-07 | Lobby spoofing against the fake lobby: fake idle entry and duplicates for an in-game instance (B1) | Autoscaler and rollout don't touch it | local |
| F-08 | Hung container (`docker pause game-3`) (M10) | Alert fires; autoscaler restarts it within 90 s | local, staging |
| F-09 | Idle client for 5 min in the lobby and in a game, through Traefik (M6) | Still connected | local |
| F-10 | VM boot without the data disk (M3) | Postgres doesn't start; alert fires | local QEMU or staging |
| D-03 | After a deploy, inspect all game containers including stopped ones (M10) | All use the deployed digest | staging, prod |
| S-17 | DB reachable only from app-prod: L4 from app-staging and ops, L7 login (M4) | L4 times out; L7 rejected | staging, prod |
| S-18 | Object Lock against local RustFS, then the platform (M8) | Version delete and bypass both AccessDenied | local, cloud |
| S-19 | Per-IP limit semantics: one IP opens connections on two entry points (M6) | Documented: per router or global | local |
| G-01 | Personal data in Loki after a test game (M7) | 0 hits for player names and `10\.98\.` | staging |
| I-05 | Stage 1 unchanged: `cmk list firewallrules/portforwardingrules ipaddressid=…`, `list virtualmachines id=…` before and after every apply (B4, M1) | Diff empty | every apply |
| P-04 | Stress to failure: raise games and players until p95 > 200 ms or OOM (m10) | Breaking point reported | prod window |
| R-06 | Restore from a CloudStack volume snapshot once (m5) | Checksums match | staging |

### 4.3 Additional evidence rules

- **Negative control.** Every test names one: how we know the test *can* fail. Examples:
  an open port the scanner must find, an alert that must fire and then resolve. Run
  each control once.
- **Fixed pass criteria.** The criterion is written into `INDEX.md` *before* the run.
  Failed runs stay in the evidence and appear in the report.
- **Record the conditions** under which a measured value holds: CPU and memory limits,
  number of instances, load source (which IPs, which network path).
- **Outage rule up front.** Platform outages are excluded from the error budget only
  if they're announced on `docs.cloud.dibse.at/news` or confirmed by the lecturers.
  Fix this rule before measuring.
- **Scrub before commit.** Evidence files are checked for NetBird IPs and player names
  as well as secrets; gitleaks finds secrets only.

---

## 5. Minor

- **m1 Snapshot policies as code.** `cloudstack_snapshot_policy` exists in the
  provider, so it replaces `infra/scripts/snapshot_policies.sh` and M8. The snapshot
  limit is 20 and 2 × 7 = 14, so drills must clean up the manual snapshots they create.
- **m2 ntfy built-in template.** `?template=alertmanager` (or header `X-Template`)
  exists since ntfy v2.14.0, so no adapter container is needed. Set Alertmanager
  `group_interval`/`repeat_interval` so a flood on 04.02 doesn't hit ntfy.sh rate
  limits.
- **m3 Firewall check via API.** Add a read-only API check that compares the exact
  (port, CIDR) set of all rules (§4.1).
- **m4 Grafana lockout.** Port 3000 is reachable by every VPN user. Grafana's
  brute-force protection locks a *username* after failed logins, so anyone can lock
  out `admin` during the demo. Rename the admin login and use personal accounts, or
  reach Grafana only through the bastion.
- **m5 Restore validation.** Compare per-table checksums, e.g. `SELECT md5(string_agg(t::text,
  ',' ORDER BY …)) FROM … t`. Restore once into a fresh volume (real disaster
  recovery) and once from a volume snapshot (R-06). Snapshots are claimed as the
  second backup path but never tested.
- **m6 Visible in the shared lobby.** Staging is visible to all groups and is an extra
  target on 04.02. `Team02 Local #1` sends other groups to a LAN IP. Use the fake
  lobby locally, and keep staging game containers stopped outside test windows.
- **m7 Public evidence.** gitleaks doesn't find personal data, so scrub `10.98.x.x`
  and player names from evidence files in the public repo (§4.3).
- **m8 Dependabot and CodeQL** default to `main`. Set `target-branch: cloud-project`
  in `dependabot.yml` and run CodeQL on `cloud-project`.
- **m9 Rollback limits.** Never roll back to an image without V3: old code inserts
  `username`, which no longer exists. This is safe as planned, because V3 ships in the
  first image; write it down. The rollback time excludes waiting for approval; say so
  in the SLO.
- **m10 k6 scope.** "Cheapest valid commands" means implementing board logic (push,
  then a reachable move). Cheaper and still honest: measure the round trip of
  `ROTATE_TILE` → state event during the player's own turn, and fill the other seats
  with `TOGGLE_AI`. Add P-04.
- **m11 cosign has low value here.** The same workflow signs and verifies, so it adds
  little against a compromised workflow. What matters is deploying by digest
  (`image@sha256:…`), passed from the build job to the deploy job. cosign is a cut
  candidate.
- **m12 S3 key scope.** The per-project S3 key on app-staging and db-prod can also
  delete `team02-tfstate` versions. Either upload backups from one host only, or
  document it in the threat model.
- **m13 `.env` persists.** The `.env` must stay on the hosts, because the autoscaler
  (`up -d`) and recreates need it. Say so in D10 (0600, owner `deploy`); it isn't only
  present during a deploy.
- **m14 Healthcheck binary.** Check that the runtime image has `curl` or `wget`.
  Otherwise use a bash `/dev/tcp` check or a tiny Java check. Not verified here.
- **m15 SRE basics.** Replace `ErrorBudgetBurn (1 h < 99.5 %)` with a two-window
  burn-rate alert (e.g. 1 h and 5 min at 14.4× the budget rate). Also write one
  blameless postmortem from a drill or game day. Both are cheap and strong material
  for the jury.
- **m16 SSH reuse.** `deploy.sh` reuses one SSH connection per VM (`ControlMaster`).
- **m17 Scope of "progress lost ≤ last move".** It holds for container crashes inside
  the reconnect window. After a VM reboot, the game is resumed only if the players
  rejoin within 30 s of the restore; otherwise the AI plays on. Scope the claim
  accordingly in the report.
- **m18 Manual step M2.** Since no bucket resource exists in the provider, check
  `cmk create bucket` (CloudStack ≥ 4.19 has the API). If it works on our platform,
  bucket creation becomes code too.

---

## 6. Platform and tool assumptions (brief §7.8 and more)

| Assumption | Result | Source |
|---|---|---|
| `cloudstack_port_forward` supports port ranges | **Yes**: `public_end_port`, `private_end_port` | provider docs `r/port_forward` |
| `managed` default false; with false, unknown rules are left alone | **Yes**; Read ignores rules not in state | provider docs + `resource_cloudstack_port_forward.go` |
| Port forwards don't open the firewall implicitly | **Yes**: `SetOpenfirewall(false)` "in any case" | `resource_cloudstack_port_forward.go` |
| Fixed `ip_address` on instances | **Yes**, ForceNew | provider docs `r/instance` |
| `user_data` change replaces the VM | **No**: in place, VM stop/start (M2) | `resource_cloudstack_instance.go` |
| Data disk follows a replaced VM | **Doubtful** (M3) | `resource_cloudstack_disk.go` (source reading) |
| `cloudstack_attach_volume` resource | **Doesn't exist** | provider `r/` listing |
| Import of network/IP | Supported, ID format `project/<id>`, **not needed** (M1) | provider docs |
| Network data source | **None**; `data "cloudstack_ipaddress"` exists | provider `d/` listing |
| `createSnapshotPolicy` | **Resource exists**: `cloudstack_snapshot_policy` | provider `r/snapshot_policy` |
| `createBucket` | No provider resource; API not checked | provider listing |
| RustFS Object Lock protects against key leak | **Only compliance mode**; governance bypass not documented for RustFS | docs.rustfs.com object lock; S3 generic |
| ntfy renders Alertmanager JSON | **Yes**, built-in template since v2.14.0 | docs.ntfy.sh (via page summary) |
| Traefik InFlightConn per source IP | **Yes**; counter shared across routers **not stated** | doc.traefik.io inflightconn |
| Traefik TCP access logs | **No** (HTTP only; open PR #11998) | community.traefik.io, GitHub |
| Traefik routes only healthy Docker containers | **Yes** (`starting`/`unhealthy` filtered) | `allowEmptyServices` docs, traefik#7732 |
| Traefik `readTimeout` | Default 60 s; effect on TCP routers **not stated**, so test it (F-09) | doc.traefik.io entrypoints |
| Traefik open-connections metric per entry point | `traefik_open_connections{entrypoint,protocol}` (via page summary) | doc.traefik.io metrics |
| Self-hosted runner on public repo | Advised against by GitHub and OWASP (M9) | OWASP cheat sheet |
| Hairpin NAT on the VR (VM → own public IP) | Not documented; issue reports exist, so test it | apache/cloudstack#3763 |
| Laptops arrive with NetBird IP, other teams with SNAT IP | **Yes** | `network.txt`, `vpn.txt` |
| Snapshot limit | 20 snapshots / 400 GB | `platform.txt` |

Not re-verified here: OpenTofu `mock_provider` (OpenTofu ≥ 1.8), and whether the
Temurin JRE image includes curl.

---

## 7. Feasibility: critical path, owners, cut list

**Critical path**, assuming prod must be live by 07.12. to get 7 days of availability
data:

| Dates | Work (parallel streams) |
|---|---|
| Sat 28.11. – Mon 30.11. | M-00 memory gate · Dockerfile with healthcheck/JVM flags · fake lobby · Traefik spike (TCP vs HTTP, idle, per-IP) · RustFS lock test · **manual M1–M6 + mail to lecturers (RAM, TLS)** · Stage 1 autoscaler recon (B4) |
| Tue 01.12. – Thu 03.12. | Compose stacks (Tasks 5–8) · IaC (Task 11) · pipeline (Task 12) |
| Fri 04.12. | Apply #1 (ops, staging), runner; staging core: deploy, smoke, kill test, restore drill |
| Sat 05.12. – Mon 07.12. | Apply #2, prod live, **availability clock starts** |
| Tue 08.12. – Fri 11.12. | SLO load test, reboot tests, security checks, RUNBOOK and DATENSCHUTZ; report draft 10.12. |
| Sat 12.12. – Mon 14.12. | Report final, submit 14.12. |
| 15.12. – 17.12. | Demo rehearsal with recorded fallback, presentation |

If prod is live later than 07.12., report availability over the days actually measured
and say so. That's better than stretching the window.

**Owners.** Use one owner per stream: (1) image, app config and tests;
(2) IaC and cloud-init; (3) DB and backup; (4) observability; (5) pipeline and
security, plus the report. Obvious fits from the history: Thomas wrote the persistence
code (Tasks 1, 6, M11), and Romed built and documented Stage 1 (Tasks 11, 13).

**Cut first, in this order:** `act` → cosign/syft (keep deploy by digest) → QEMU
boot tests (use `cloud-init schema` + one staging boot) → `tofu test` mocks (keep
`plan_guard.sh` + I-05) → teammate reproduction for every goal (keep restore and kill
test) → 3 runs for the reboot test.

**Never cut:** restore drill, kill test with phone alert, pipeline with approval,
Trivy and gitleaks, port scan plus API rule check, SLO load test, DATENSCHUTZ, RUNBOOK,
report, demo rehearsal.

---

## 8. What is good and should stay

- **Lobby-based cutover.** Discovery runs through the lobby, which allows a separate
  prod port range. Cutover is one API call, and so is rollback. That's elegant and
  easy to explain.
- **Stage 1 isolation.** Stage 1 isn't in the state, and `managed=false` is required
  everywhere. The provider behaves as assumed (verified, §6).
- **Secrets handling.** Nothing in user data or state, state encryption `enforced`, an
  offline age key, environment secrets with required reviewers for prod.
- **Liveness-only healthcheck.** It doesn't include the DB, so a DB outage doesn't make
  Traefik drop all games. Keep it, and keep the actuator on a separate internal port.
- **Data minimisation in code.** V3 drops `username`, and snapshots are deleted at game
  end or abort (verified: `JdbcGameRecorder.java:104`, `:166`).
- **Evidence protocol.** `INDEX.md` as report chapter 4, 3 runs with the median, a
  teammate reproducing tests.
- **Threat model** in STRIDE-lite form, the fault-injection list (F-02/F-03 DB tests in
  particular), and the plan guard with fixtures.
- **Pinning** of images by digest and of actions by SHA. Trivy, CodeQL and Dependabot
  as gates.
- **Click-by-click manual steps** with the reason for each setting.
- **A dedicated DB VM for prod** (D5) as preparation for Stage 3, if the RAM gate
  allows it.
- **Rolling deploy with drain and a pause file.** It stays, with B1 and M10 applied.

---

## 9. Decisions needed from the team

1. **M1:** Own network 10.1.2.0/24 for Stage 2 (recommended), or keep D1 (C) without
   imports.
2. **M6:** Traefik HTTP routers (recommended) or TCP routers. Also the per-IP limit for
   04.02.
3. **B3:** Order of RAM fallbacks: ask the lecturers → slim staging + swap → prod
   Postgres on app-prod → downscale the stopped Stage 1 VM at cutover (touches
   Stage 1).
4. **B4:** Lobby names for Stage 2 prod and staging.
5. **M8:** Compliance-mode Object Lock, which makes backups undeletable for 14 days,
   even by us.
6. **M9:** Branch protection on `cloud-project` (how strict), and whether the residual
   runner risk is acceptable.
7. **M11:** Flyway as a pipeline job with a separate runtime role.
8. **Publishing this review:** the repo is public. B1, M6 and M7 describe how to
   disrupt our system on 04.02, so consider committing this file only after the fixes
   are in, or keeping it out of the public repo.
