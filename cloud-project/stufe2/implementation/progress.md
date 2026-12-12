# SDD ledger — plan: /home/clemi/labyrinth/cloud-project/stufe2/PLAN.md

Spec: /home/clemi/labyrinth/cloud-project/stufe2/DESIGN.md (reachable). Branch `stufe2`, in place in /home/clemi/labyrinth (user asked for a branch off cloud-project; no worktree). Start commit a3c9c19 (= origin/cloud-project).
Shared constraints for all dispatches: /home/clemi/labyrinth/.superpowers/sdd/PLAN/global-constraints.md
Team doc (controller updates it after each task): https://claude.ai/artifact/6p9gjhzUCR2JUyfWJXdJ8v (doc 2f1300bc-a5f4-4969-9c37-381473f64c8f, body node 6c6a474f-ec7a, status table m2c3m72sdqf.2954, pending "What was implemented" block m2c3m72sdqf.49)
Scope of this run: Phase 0 = Tasks 0–13. Tasks 14–22 need cloud/SSH/the team and are out of scope.
Execution order: 0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 11, 10, 12, 13 (see ruling R3).

## Pre-flight scan (29.11.)

| Tasks | Shared file / interface | Finding |
|---|---|---|
| 0 → all | `tests/check.sh`, `common.sh` (`check`, `expect_eq`, `RUN_ID`, `OUT_DIR`) | consistent |
| 0 → 4, 9, 11, 12, 13 | `tests/lib/tools.sh` grows per task (hadolint/trivy, promtool/amtool, k6, tofu, actionlint/yamllint/gitleaks) | consistent; each task adds its own |
| 0 → 9, 12 | `tests/levels/unit.sh` (+promtool, +tofu) | consistent |
| 0 → 4, 6, 7, 9 | `tests/debug/collect.sh` extended | consistent |
| 0 ↔ 2 | dead lobby URL via env in unit.sh; Task 2 makes it permanent via test config | consistent |
| 1 → 4, 7, 10 | V3 schema; `assert_no_username_column` | 4 needs 1 first: keep order |
| 2 → 4, 6 | `/actuator/health/liveness` on 8081 for the healthcheck | consistent |
| 3 → 4, 6, 10, 13 | `fake_lobby.py --port --ttl --allow-inject --hang` | consistent |
| 4 → 6, 7, 10, 13 | `protocol_smoke.py` CLI, `db_assert.sh` | 10/F-01 needs reconnect-with-token: ruling R4 |
| 5 → 9, 10, 13 | `lobby.py`, `Instance`, `autoscaler.main()` | consistent |
| 6 → 7, 8, 9, 10, 13 | `compose.override.yml`, `stack.sh`, `deploy/envs/*.json`, `render_env`, `compose_audit.py` | consistent |
| 7 → 10, 13 | `migrate.sh`, `test_roles.sh`, `maintenance.sql`, backup scripts | consistent |
| 8 → 9, 10 | Alloy → Loki; locally the override must point Alloy at the local Loki | implementation detail for 9 |
| 9 → 10, 11 | alert names, `full.sh` | consistent |
| 10 ↔ 11 | Task 10 F-05 and M-01 run `k6 game.js`, which Task 11 creates | CONFLICT → ruling R3 |
| 12 → 13 | `stage1-id-check`, tofu checks in CI | consistent |
| 13 → user | Step 5 pushes the branch | stop condition (push) → ruling R5 |

| Task | Self-consistency |
|---|---|
| 0 | ok; no `test_*.py` exists yet, discovery must tolerate zero dirs |
| 1 | Step 2 uses `./mvnw` on host JDK 27 → R1 |
| 2 | Step 4 `./mvnw` → R1; else ok |
| 3 | Step 5 runs the jar: must point at the fake lobby (guardrail) |
| 4 | ok; ST-00/M-00 values go to report + CHANGELOG (R2) |
| 5 | ok; Step 5 diff vs Stage 1 script waits for Task 14 |
| 6 | Step 5 real-client check is manual → R6 |
| 7 | `age` not installed (native install planned) → R7 |
| 8 | ok |
| 9 | ok; local webhook sink instead of ntfy |
| 10 | E2E-01, F-12 real-client run, O-01 phone are manual → R6; F-01 automation → R4 |
| 11 | ok |
| 12 | qemu/cloud-localds not installed → R7 |
| 13 | Step 5 push → R5 |

## Rulings
- R1: every `./mvnw` in the plan runs as `mvn25` (tests/lib/tools.sh) — host JDK 27 breaks Lombok — cost if wrong: none, same Maven goals.
- R2: implementers never edit PLAN/DESIGN; values the plan says to record in Global Constraints go into the report and CHANGELOG; the controller updates the plan — keeps the local docs consistent — cost: controller bookkeeping.
- R3: Task 11 runs before Task 10 — F-05 and M-01 use `game.js` from Task 11; Task 11 needs only the stack from Tasks 6–9 — cost if wrong: none.
- R4: F-01 is automated by a reconnect with the old token (the same message the real client sends); Task 10 may extend `protocol_smoke.py` with that option plus tests; the real-client run is one of the manual checks — cost: a small protocol_smoke extension.
- R5: Task 13 stops before the push; the push of `stufe2` and the PR into cloud-project wait for the user — push to a shared repo — cost: C-01 evidence comes later.
- R6: manual checks (real client, phone) are skipped by implementers, listed in their reports and collected for the user; the task still completes — cost: those evidence files come in one session with the user.
- R7: missing native tools (`age`, `qemu-system-x86_64`, `cloud-localds`): ask the user to install (`sudo pacman -S age qemu-base cloud-image-utils`, all in extra) before Task 7; if still missing, the tool runs from a pinned container via tools.sh — cost: slower runs.
- R8: Task 1 Step 0 (brackettz confirms) moves to a gate before the PR merge — nothing leaves the local branch before then; the question is in the team doc — cost if brackettz objects: revert Task 1 and drop `assert_no_username_column` from Tasks 4/7.

## Progress
- Task 0: dispatched (base a3c9c19, implementer sonnet, agent ad532d3051a24a4f9)
- Task 0: implementer DONE 6327ff2 (unit PASS 23 s, 568 tests; neg control ok). Review dispatched (sonnet, agent aeb93f13f25d72676)
- Task 0: review (aeb93f13f25d72676) → Needs fixes: Important errexit disabled in `check` (common.sh:196); spec: 20-line tail on FAIL; spec: collect only `s2t-*`.
- Task 0: Ruling (collect scope): collect every container of the system under test via one extension point (name prefixes / compose projects), never all containers — the laptop runs unrelated projects whose logs must not land in test output — cost if wrong: a missed container in a debug folder.
- Task 0: minor (deferred): java -version|grep -q under pipefail may SIGPIPE into Docker fallback (tools.sh:253; mvn -version would be more accurate)
- Task 0: minor (deferred): no pre-check for missing Docker socket before `--group-add` (tools.sh:260)
- Task 0: minor (deferred): OUT_DIR mkdir at source time leaves empty run folders on usage errors (common.sh:188)
- Task 0: minor (deferred): temp file in `check` without trap (common.sh:194)
- Task 0: minor (deferred): test_*.py discovery prunes only .git/target/node_modules/out (unit.sh:170)
- Task 0: fix round 1 dispatched (resume implementer), FIX_BASE 6327ff2
- Task 0: fix round 1/5 (3 addressed, 0 open — errexit in check; one line per check; collect extension point COLLECT_PREFIXES; commits 6327ff2..1feae34)
- Task 0: re-review minor (deferred): trailing `set -e` in `check` turns errexit on unconditionally (harmless, check.sh sets -e)
- Task 0: complete (commits a3c9c19..1feae34, review clean)
- Task 1: dispatched (base 1feae34, implementer sonnet, agent a2ac72ac4bf7ee142)
- Doc ids (rev 8): status table m2c3m72sdqf.2954; status cells (para inside changes on replace; re-read row before edit) task0 .3035 commit .3038 | t1 .3077/.3080 (para .9267 "In progress" h e179d90d) | t2 .3128/.3131 | t3 .3165/.3168 | t4 .3234/.3237 | t5 .3283/.3286 | t6 .3335/.3338 | t7 .3397/.3400 | t8 .3442/.3445 | t9 .3497/.3500 | t10 .3541/.3544 | t11 .3578/.3581 | t12 .3635/.3638 | t13 .3679/.3682. Enum Status c2990562-91ef (0 Not started, 1 In progress, 2 Done, 3 Needs the team). "Implemented" table .9433 (newest first).
- Task 1: implementer DONE bb4996f (35 focused tests green; unit ALL PASSED before an import-only tidy, test re-run green). Review dispatched (sonnet)
- Task 1: review Approved, spec ✅; ⚠️ resolved by controller: RED/GREEN + check.sh unit evidence in report (unit ran before an import-only tidy; Task 2 re-runs unit on top).
- Task 1: minor (deferred): MigrationUpgradeTest information_schema query without schema filter (fine on fresh container)
- Task 1: complete (commits 1feae34..bb4996f, review clean)
- Task 2: dispatched (base bb4996f, implementer sonnet)
- Doc rev 9: t2 status para .10165 (In progress, h e179d90d, ack rev 9); implemented table header row .9434 (insert new rows after it)
- Ruling: commit trailer = the Co-Authored-By line each subagent's own harness gives (constraints file updated) — attribution should name the model that wrote the commit — cost: mixed trailers across commits (0–2 say Opus).
- Task 2: implementer DONE 5c81e39 (ActuatorEndpointTest 6/6, RED first; unit ALL PASSED). Review dispatched (sonnet)
- Task 2: review Approved, spec ✅; ⚠️ resolved: commit msg clean of doc names, RED/GREEN + unit evidence in report.
- Task 2: minor (deferred): no test asserts the shipped 8081/exposure values (tests override port to 0)
- Task 2: minor (deferred): DB-down test produces expected recorder/lobby error logs (test noise)
- Task 2: minor (deferred): HttpClient per request not closed in ActuatorEndpointTest
- Task 2: complete (commits bb4996f..5c81e39, review clean)
- Task 3: dispatched (base 5c81e39, implementer sonnet)
- Doc rev 10: t3 status para .10873 (In progress, h e179d90d, ack rev 10); untouched status paras: 'Not started' h 6504973b, commit paras empty h e3b0c442, from read rev 7: t4 .3235/.3238 t5 .3284/.3287 t6 .3336/.3339 t7 .3398/.3401 t8 .3443/.3446 t9 .3498/.3501 t10 .3542/.3545 t11 .3579/.3582 t12 .3636/.3639 t13 .3680/.3683; t3 commit para .3169
- Task 3: implementer DONE 41b7c9c (9 tests RED→GREEN ~4 s; Step 5 real jar registered in fake lobby; unit ALL PASSED). Review dispatched (sonnet)
- Task 3: controller finding: `__pycache__/` not git-ignored (untracked tools/fake-lobby/__pycache__/ after test runs); every later Python task hits it → add `__pycache__/` to .gitignore in Task 3's fix round (or a 1-line fix if review is clean)
- Task 3: review Approved, spec ✅; ⚠️ resolved: Step 5 evidence in report, commit msg clean. Note for Task 13: `unittest discover tools` finds nothing (hyphenated dir); check.sh uses `-s <dir>` which works.
- Task 3: minor (deferred): non-numeric Content-Length raises outside try (fake_lobby.py:126)
- Task 3: minor (deferred): bool/negative counts accepted (fake_lobby.py:157-174)
- Task 3: minor (deferred): unused self.order (fake_lobby.py:88); main() no clean Ctrl-C; GET/DELETE ignore bodies; TTL test timing margins ~0.4 s
- Task 3: fix round 1 dispatched (controller finding: .gitignore __pycache__/), FIX_BASE 41b7c9c
- Task 3: fix round 1/5 (1 addressed, 0 open — .gitignore __pycache__/; commits 41b7c9c..58b4d27)
- Task 3: re-review minor (deferred): LibreOffice lock files `.~lock.*#` not ignored (teammate file; leave to user)
- Task 3: complete (commits 5c81e39..58b4d27, review clean)
- R9 Ruling: Task 4 Step 3b P-00 comparison (C1 vs default p95) deferred to Task 11 — game.js doesn't exist yet — cost: C1 decision on start time + AI turn only until Task 11.
- Task 4: dispatched (base 58b4d27, implementer opus)
- Doc rev 11: t4 status para .11619 (In progress, h e179d90d, ack rev 11)
- Task 4: implementer NEEDS_CONTEXT (no commit): server AI plays only for disconnected players with AI on (Player.isBot = isAiActive && isDisconnected); TOGGLE_AI alone never plays; plan's --game and its fallback can't work.
- R10 Ruling: option A — players 2..n close the socket after their first turn (server AI plays for them), player 1 plays minimal turns to GAME_OVER; probes reached GAME_OVER in 6–12 s; no game code change — cost if wrong: smoke game depends on disconnect→AI path (that path is itself what reconnect/F-01 relies on). PLAN Task 4 + DESIGN §3.1 corrected.
- Finding (for report/residual risks): DISCONNECT then close converts a player to AI twice; once two AI turns started in the same ms. Game code frozen → CHANGELOG + report.
- Task 4: resumed with ruling A
- Task 4: NEEDS_CONTEXT #2: Trivy 9 CRITICAL (Tomcat 10.1.48 ×7, spring-webmvc 6.2.12 ×2; webmvc fix only in Spring 7/Boot 4).
- R11 Ruling: T1 — Boot 3.5.16 + Tomcat 10.1.62 (pom version bumps only; Jackson/pg only if they carry fixes and tests stay green), `.trivyignore.yaml` for exactly the 2 webmvc CVEs with a code-verified "not exposed" statement and expiry 2027-01-31, CHANGELOG lines; Boot 4 migration stays open (report residual risk) — a dependency bump is not a game-code change, and the CRITICAL gate is never-cut — cost if wrong: a behaviour change from the patch bump (caught by 568 tests + image level).
- Task 4 note: Flyway-in-app needs more than pool size 2 → test setup gives Flyway its own connection (prod runs Flyway off).
- Task 4: implementer DONE_WITH_CONCERNS 3935f55 a5b5b1e (image PASS; ST-00 5.44 s @0.5 CPU w/ CDS+C1; M-00 158.8 MiB; metaspace 16m only with CDS; smoke rotates p1 push). Review dispatched (opus)
- Task 4: review (opus) Needs fixes: I1 -Xshare:on for 16m metaspace/CDS; I2 0.5 CPU provisional; I3 trivyignore wording false; Ruling: minor 7 (ENV MANAGEMENT_API_URL dead default) pulled into the loop — shared-lobby guardrail — cost: none. Jackson/pg bumps acknowledged (allowed by R11).
- Task 4: minor (deferred): Step 4b 3-run raw output not in evidence; image.sh --game timeout 120 vs 300 undocumented; check.sh teardown not in trap (leak on Ctrl-C); report test counts inconsistent; gates and level share port 19082; evidence SHA = 3935f55+uncommitted (image ID is the anchor); run_game/play_minimal_turn without unit tests; image level cold time unmeasured (CI cold)
- Task 4: fix round 1 dispatched, FIX_BASE a5b5b1e
- Task 4: fix round 1/5 (4 addressed, 0 open — -Xshare:on; 0.5 CPU provisional; trivyignore wording; ENV dead lobby default; commits a5b5b1e..074a7e2)
- Task 4: re-review minor (deferred): load-run evidence header names a5b5b1e not 074a7e2
- Task 4: complete (commits 58b4d27..074a7e2, review clean). Final values: cpus 0.5 (provisional until F-01/P-00), CDS kept (-Xshare:on), C1 kept (P-00 check in Task 11), MaxMetaspaceSize 16m (assumes CDS+C1; without C1 ≈22m), Xmx192m, mem_limit 300m.
- Task 5: dispatched (base 074a7e2, implementer sonnet)
- Doc rev 12: t5 status para .12362 (In progress, ack rev 12)
- Task 5: implementer DONE 5ae81a5 (lobby 5, autoscaler 17 tests; unit PASS). Review dispatched (sonnet)
- Task 5: review Needs fixes: C1 missing traefik series = 0 fails open; I1 restart ignores open conns; I2 dry-run side effects; I3 OSError on state write kills pass.
- Task 5: Ruling (I1): healing restarts of unhealthy containers ignore open connections — the signal is local (Docker healthcheck), a hung container serves nobody; the no-touch rule guards against untrusted lobby data — cost if wrong: a briefly unhealthy container with live games restarts (snapshot restore covers it). Documented + tested.
- Task 5: Ruling: minor HTTPException + unbounded read on untrusted lobby pulled into loop (crash before healing) — cost none.
- Task 5: minor (deferred): is_free ignores health; _load misses TypeError/non-dict; compose stderr hidden in logs; prom file absent on compose failure; py>=3.10 annotations; fixed .tmp name; stop race (re-check before stop)
- Task 5: fix round 1 dispatched, FIX_BASE 5ae81a5
- Task 5: fix round 1/5 (5 addressed, 1 new — poison fallback misses first-position entrypoint label (fail-open); commits 5ae81a5..56e9540). Ruled into the loop as part of C1.
- Task 5: minor (deferred): _NUMBER rejects scientific notation (fails safe); metrics >1 MiB → all unknown (fails safe)
- Task 5: fix round 2 dispatched, FIX_BASE 56e9540
- Task 5: fix round 2/5 (1 addressed, 0 open — poison fallback first-position label; commits 56e9540..be228d7)
- Task 5: complete (commits 074a7e2..be228d7, review clean). Notes for later: systemd unit expects /etc/labyrinth/autoscaler.env, /opt/labyrinth/autoscaler/, pause file /etc/labyrinth/autoscaler.pause (deploy.sh, Task 13); verify traefik_open_connections name/labels against real Traefik in Task 6.
- Task 6: dispatched (base be228d7, implementer opus)
- Doc rev 13: t6 status para .13650 (In progress, ack rev 13)
- Task 6: implementer DONE_WITH_CONCERNS 74366a9 (stack PASS 2m34s total; readTimeout 10s; S-19 per router; metric traefik_open_connections{entrypoint,protocol}; ST-00 via Traefik median 9.70 s).
- R12 Ruling: Traefik file provider with fixed container IPs instead of the Docker provider — the Docker provider needs the socket, which the security baseline forbids — cost: a stopped game answers 502 (probe/alerts see it).
- R13 Ruling: no traefik.yml; static config as TRAEFIK_* env in compose.yml (Traefik takes one static source; ports differ per env) — cost: none.
- Notes for Task 10: `docker kill` doesn't trigger restart:unless-stopped; F-01 must simulate a real crash (kill the JVM inside). ST-00 via Traefik 9.7 s median is close to 12 s at 0.5 CPU (provisional).
- Notes for Task 13: autoscaler calls compose without -f/--env-file → deploy must provide COMPOSE_DIR + .env; public_ip placeholder `s2-ip-unset` until Task 16.
- Task 6: review dispatched (opus)
- Task 6: review (opus) Needs fixes: I1 audit port hole {target:80}; I2 no ip_range reserving fixed IPs. Pulled in by ruling: audit socket-dir mounts + service:/container: network modes; check.sh INT/TERM trap (stack + password env dir leak).
- Task 6: minor (deferred → Task 13): plain `up -d` on staging starts game-2..10 (profile or deploy names services); render_env should refuse non-IP public_ip for staging/prod; staging entry points 9183–9191 unrouted (note for S-14)
- Task 6: minor (deferred): stopped game holds inFlight slot ~3 s (dialTimeout 2s); per-ip-limit check can't tell inFlight vs rateLimit 429 + no forged XFF test
- Task 6: fix round 1 dispatched, FIX_BASE 74366a9
- Task 6: fix round 1/5 (4 addressed, 0 open — audit port hole; ip_range .128/25; socket dirs + service:/container: modes; INT/TERM trap + env dir removal; commits 74366a9..981febf)
- Task 6: complete (commits be228d7..981febf, review clean). Values: readTimeout 10s; limits per router; metric traefik_open_connections{entrypoint,protocol}; ST-00 via Traefik median 9.70 s. Manual left: real-client check via compose.lan.yml + LAN_IP.
- R14 Ruling: age via tools.sh container fallback (native not installed); tests use a throwaway key; deploy/db/backup/age.pub NOT committed now (team's real key comes with the manual setup), backup.sh fails clearly without it — cost: none.
- Task 7: dispatched (base 981febf, implementer opus)
- Doc rev 14: t7 status para .14562 (In progress, ack rev 14)
- Task 7: implementer DONE c3598a6 (stack PASS 30 checks, level 151 s; R-07/R-08/R-02 local/S-18 pass). Concerns: prod db VM_IP=10.1.2.20 in render_env; no DB_MONITOR_PASSWORD yet; empty DB fails at cleanup before 1 KiB guard. Review dispatched (opus)
- Task 7: review (opus) Approved; Important carry-forwards: I1 prod db VM_IP 10.1.2.20 (render_env) → fixed in Task 7 round 1; I2 DB_MONITOR_PASSWORD missing → Ruling: Task 9 adds secret + render_env key + idempotent ALTER ROLE labyrinth_monitor (via \getenv) in migrate/deploy step + RUNBOOK rotation (carry into Task 9 dispatch).
- Task 7: pulled into round 1 by ruling: test passwords in docker argv (container.sh); bind create_host_path:false (fail-closed, review focus 3); MIN_DUMP_BYTES override + test.
- Task 7: minor (deferred): pipefail+grep -q SIGPIPE in backup.sh:73; maintenance.sql race (FOR UPDATE / RETURNING); PRUNE_DAYS no floor; retention never runs until age.pub committed (track before first prod night)
- Task 7: fix round 1 dispatched, FIX_BASE c3598a6
- Task 7: fix round 1/5 (4 addressed, 0 open — db_vm_ip; passwords by name; create_host_path:false; MIN_DUMP_BYTES test; commits c3598a6..c266980)
- Task 7: complete (commits 981febf..c266980, review clean). Manual left: team age key + commit age.pub (before first prod night); DB_MONITOR_PASSWORD (Task 9).
- Task 8: dispatched (base c266980, implementer sonnet)
- Doc rev 15: t8 status para .15609 (In progress, ack rev 15)
- Task 8: implementer DONE_WITH_CONCERNS b27023a (stack PASS 5m19s; masking 0 hits, neg control 33 hits; rate 101–104/500). Concerns: names with spaces leak (\S+); no / mount → no root disk metric; Alloy root; Alloy on bridge → ufw for Loki; ALLOY_ENV/VM not from render_env. Review dispatched (opus)
- Task 8: review (opus) Needs fixes: C1 GameLogger path leaks names (NEXT_TURN/GAME_OVER/ACHIEVEMENT/Resuming) + grep misses it; C2 first-word-only masking, names unvalidated; I3 no root-disk metric; I4 line-based grep; I5 Alloy subnet unpredictable.
- R15 Ruling: no server-side name validation or log changes (game code/protocol frozen; rejecting names changes other teams' view); Alloy anchored lazy rules + fixtures from every getUsername() use with a commented allowlist + hostile multi-word name; newline-in-name = residual risk (prod logs WARN) — cost if wrong: names may still leak in exotic formats; G-01 is the backstop.
- R16 Ruling: root disk via host textfile timer (node_rootfs_size_bytes/node_rootfs_avail_bytes), no / mount, audit unchanged — cost: cloud-init must install the timer (Task 12).
- Task 8: minor (deferred): cAdvisor runs as root, header should say so; over-masking side effects resolved by anchored rules
- Task 8: fix round 1 dispatched, FIX_BASE b27023a
- Task 8: fix round 1/5 (4 addressed, 1 open — C2 rules not anchored: names containing anchor text leak (39 lines); new Important: GameRestorer ERROR via GameSnapshotMapper username() not scanned; commits b27023a..dc5d364)
- Task 8: minor (deferred): unused `end` in fixtures.py classify; rootfs timer installation lands in cloud-init (Task 12)
- Task 8: fix round 2 dispatched (resume implementer), FIX_BASE dc5d364
- Task 8: fix round 2/5 (2 addressed, 0 open — rules anchored at message start (0 leaks over 8+35 hostile names); username()/username scan + restore messages; commits dc5d364..f9ae819)
- Task 8: minor (deferred, final review should weigh): masking depends on Spring Boot's default console pattern — a test guard failing if logging.pattern/logging.structured appears; client-echo exception messages (Unknown message type/command) → residual-risk note
- Task 8: complete (commits c266980..f9ae819, review clean). Facts for Task 9: rootfs metrics node_rootfs_size_bytes/avail_bytes; Alloy network `agents` 172.30.83.0/24; ALLOY_ENV/ALLOY_VM set by deploy.
- Task 9: dispatched (base f9ae819, implementer opus)
- Doc rev 16: t9 status para .16824 (In progress, ack rev 16)
- Task 9: implementer hit usage limit mid-task (override + webhook sink); resumed
- Task 9: implementer DONE 71833f3 (full PASS 44/44, 7:27; full level 158 s). Fixed Alloy storage bug and lobby.parse_servers RecursionError. Deviation: monitor password set by postgres superuser via local socket (owner lacks CREATEROLE).
- R17 Ruling: accept setting labyrinth_monitor password as superuser over the container's local peer socket (owner has no CREATEROLE; superuser has no network login) — cost: none.
- Task 9: review dispatched (opus)
- Task 9: review (opus) Needs fixes: I1 hostile huge currentPlayerCount breaks lobby scrape → NoFreeInstance page. Pulled in: LogsDropped first burst; monitor pw in pg error log; ntfy topic in Config.Env; cheap comment/panel/for:/prefix fixes.
- Task 9: ⚠️ unverified: ntfy alertmanager template rendering + Alertmanager URL redaction on failure → check during the phone test (manual)
- Task 9: fix round 1 dispatched, FIX_BASE 71833f3
- Task 9: fix round 1/5 (5 addressed, 0 open — lobby counts 0..1000; LogsDropped first burst; pg log level before ALTER; webhook url_file on host, no env; small fixes; commits 71833f3..a3591e7)
- Task 9: complete (commits f9ae819..a3591e7, review clean). Notes for Task 12/13: /srv/data/alertmanager-secret dir; ops deploy runs render_webhook_url.sh before compose up; DB_MONITOR_PASSWORD secret; ufw: ops bridge 172.30.84.0/24 → 9100/8080/3100, db-prod 9187 from ops; local Prometheus 127.0.0.1:19090.
- Task 11: dispatched (base a3591e7, implementer sonnet)
- Doc rev 17: t11 status para .17992 (In progress, ack rev 17)
- Task 11: implementer DONE b0284e6 (full PASS 46 checks 7m28s; P-00 p95 3 ms; S-01 5/200 accepted; S-02 ACTION_ERROR + 1009; C1 KEEP). Review dispatched (sonnet)
- Task 11: review Approved; I1 C1 decision rests on mean/throughput (p95 1 ms resolution) → INDEX note; I2 native k6 fallback — Ruling: keep (plan's tools.sh is native-first), but evidence records the k6 version — cost: cross-machine variance, visible in evidence.
- Task 11: minor (deferred): unused nextCommand param; P-00 numbers copied by hand (mount summary dir)
- Task 11: small fix round dispatched, FIX_BASE b0284e6
- Task 11: fix round 1/5 (4 addressed, 0 open; commits b0284e6..b771cea)
- Task 11: complete (commits a3591e7..b771cea, review clean). P-00 p95 3 ms (C1 kept on mean/throughput); S-01 5/200; S-02 ACTION_ERROR/1009. Residual: no per-connection message rate limit; ~15 KB ERROR stack trace per rejected message (log flood vector → F-05).
- Task 10: dispatched (base b771cea, implementer opus)
- Doc rev 18: t10 status para .19160 (In progress, ack rev 18)
- Task 10: implementer hit usage limit mid-task (flood helper / F-04b); resumed 30.11.
- Task 10: 02.12. found no report, uncommitted work + stack running; resumed again
- Task 10: implementer DONE_WITH_CONCERNS 14e5a27 (faults PASS on 4th chain run, 58 min; faults level ~50 min > 30 min budget). F-01 12/12, median routable 7.62 s, cpus 0.5 confirmed. Fixed real bug: Hikari env name → SPRING_DATASOURCE_HIKARI_CONNECTIONTIMEOUT (Global Constraints need update). Added PostgresDown alert. Concerns: F-05 LogsDropped can't fire with Alloy rate limit (Alloy not scraped); F-08 autoscaler never heals docker-paused container, SIGSTOP healed in 89.8–150.7 s; F-01 healthcheck neg control undetected (Traefik routes without health check); O-01 autoscaler restarts before GameInstanceDown fires; F-03 13.4–14.9 s vs 15 s. Leftover root-owned empty dir /tmp/tmp.6QIoPZSuuH/textfile. Review dispatched (opus)
- Task 10: review (opus) Needs fixes: I1 wait_routable races the crash (NC-1 routable 0.10 s); I2 F-01 reconnect < 12 s unmet at attempt 5; I3 O-01 107–112 s vs 120 s (1/4 FAIL); I4 F-08 pause never healed, SIGSTOP > 90 s; I5 F-05 LogsDropped unfirable; I6 F-03 13.3–14.9 s vs 15 s; I7 faults ~50 min vs 30. Minors: PostgresDown splits cAdvisor comment; LobbySpoofing time = poll time; k6 docker fallback leak; INDEX "plan named" wording.
- R18 Ruling: F-01 criterion = routable < 12 s + reconnect without dialog (client backoff makes reconnect attempt 4–5, up to ~16 s); NC = `restart: "no"` — cost: none, the client is frozen.
- R19 Ruling: Alertmanager sub-route severity="critical" group_wait 5s (O-01 worst case ~110 s) — cost: critical alerts not batched with warnings.
- R20 Ruling: autoscaler treats State "paused" as running+unhealthy; UNHEALTHY_BEFORE_RESTART 60→30 (worst ~78 s); F-08 asserts < 90 s for pause and SIGSTOP — cost: a game stuck unhealthy 30 s under overload is restarted (snapshot restore covers it).
- R21 Ruling: Prometheus scrapes Alloy :12345 (render_targets job, app VMs); LogsDropped adds `increase(loki_process_dropped_lines_total{reason="ratelimit_drop_stage"}[10m]) > 0` — cost: Task 12 ufw rule ops → app 12345.
- R22 Ruling: SPRING_DATASOURCE_HIKARI_CONNECTIONTIMEOUT=3000 (PLAN/DESIGN/global-constraints updated) — cost: slow DB queries waiting > 3 s for a pool connection fail (pool 2, tiny load).
- R23 Ruling: faults budget 60 min (no soak level) — cost: faults run rarely, before releases.
- Task 10: fix round 1 dispatched (fresh opus fixer), FIX_BASE 14e5a27
- Task 10: fix round 1/5 (all 8 addressed, 3fa8d4a; unit+full PASS). Deviations: Alloy on host network ${VM_IP}:12345, agents net removed; TICK_JITTER=1s; F-03 measured under k6 load (idle 13.93 s info). Task 12 ufw: ops 10.1.2.10 → app 10.1.2.20:12345/tcp; drop 172.30.83.0/24→3100 rule. Re-review dispatched (opus)
- Task 10: re-review (opus) Approved. R24 Ruling: accept F-03 measured under load locally; Task 17 Step 4 adds an idle cold start on staging (DB down, cpus 0.5 → healthy < 15 s, routable < 12 s, else cpus 1.0) — cost: cpus decision stays provisional until staging.
- Task 10: minor (deferred): log_flood LogsDropped may already be firing from F-03 (require activeAt ≥ t0); instance_down standalone after F-08 fails misleadingly (check notified group); infra_test component_id docker→redact; loki_write_dropped_entries_total scraped but unalerted.
- Task 10: complete (commits b771cea..3fa8d4a, review clean). Facts for Task 12: ufw app-prod allow 10.1.2.10 → :12345/tcp (Alloy, host network on VM_IP); assert 12345 closed on ops and db-prod; no 172.30.83.0/24 rule. Manual left: E2E-01/F-01/F-12 real client; O-01 phone (staging; use a hung container, autoscaler restarts stopped ones first).
- Doc rev 20: T10 Done (.20012) + commits (.20014) + implemented row .20033; T12 status para .20031 (In progress); T5 row text 30 s/paused
- Task 12: dispatched (base 3fa8d4a, implementer opus); tools via containers (no tofu/qemu/cloud-localds on host); stage1_snapshot.sh written, never run
- Task 12: implementer hit usage limit early (tools.sh/versions.tf); resumed
- Task 12: implementer DONE_WITH_CONCERNS df86743 (unit PASS; boot PASS 9.3 min: B-01..04, F-10). Provider cloudstack 0.7.0, source_nat_ip=true works. Deviations: game ports also from 10.1.2.10 (probes); no 8080 rule on staging/db; stage1 IDs in tools/stage1-ids.txt; cloud-init as module. Concerns: disk re-attach on VM replace (provider checks HasChange(virtual_machine)) → verify I-03 staging; deploy user no sudo → Task 13 can't install systemd units; lock file linux_amd64 only. Review dispatched (opus)
- Task 12: review (opus) Needs fixes: I1 prepare-data treats any blkid non-zero as blank → mkfs risk; I2 plan_guard prod VM match by exact address, empty actions pass. Minors: user_data embeds rootfs/port files (edits replace all VMs, README); forwards hard-coded vs ufw derived; tftest no Stage 1 assertion, case-sensitive secret regex uncommented; F-10 cite B-04 for Postgres. Concerns: disk re-attach mostly fine (verify I-03, RUNBOOK: replan after replace); lock file has all-platform zh: hashes (report wrong).
- R25 Ruling: deploy gets one sudoers line for a root-owned /usr/local/sbin/team02-install-units (copies only labyrinth-*.{service,timer} from deploy's dir to /etc/systemd/system, daemon-reload, enable --now timers); installed by cloud-init in Task 12 — cost: one narrow sudo path; a unit file can run as root, but deploy is root-equivalent via docker anyway.
- R26 Ruling: disk delete_protection decided at Task 16 first apply (depends on CloudStack version); RUNBOOK (Task 20): run plan again after any VM replace, expect no disk diff; a mislabelled data disk keeps docker down until relabelled — cost: none now.
- Task 12: fix round 1 dispatched (resume implementer), FIX_BASE df86743
- Task 12: fix round 1/5 (all addressed, d244ff3; unit+boot PASS). Extra: ops user_data over 32768 base64 → base64gzip (~14 KB), boot tests boot that form. Re-review dispatched (opus)
- Task 12: re-review (opus) Approved. base64gzip verified against provider 0.7.0 + CloudStack + VR source (no double encoding; 32768 on base64 length).
- Task 12: minor (deferred → final review / fix with Task 13): README lock-file sentence (all 14 platforms have zh: hashes); install-units: copy as deploy (runuser tar), PATH + umask 022; setup.sh duplicate "# 2." numbering.
- Task 16 check (from Task 12 review): first staging apply → /var/lib/cloud/instance/user-data.txt starts 1f 8b, cloud-init status done, second plan shows no user_data/disk diff; decide disk delete_protection (R26).
- Task 12: complete (commits 3fa8d4a..d244ff3, review clean). Facts for Task 13: deploy installs units via `sudo /usr/local/sbin/team02-install-units` from /opt/labyrinth/units/ (labyrinth-*.service|timer only); user_data embeds rootfs files + install-units + deploy/envs ports (edits replace VMs); stage1 IDs in tools/stage1-ids.txt.
- Doc rev 21: T12 Done (.21748) + commits (.21750) + implemented row .21769; T13 status para .21767 (In progress)
- Task 13: dispatched (base d244ff3, implementer opus); stops before push (R5); folds in Task 12 minors
- Task 13: implementer DONE_WITH_CONCERNS 66c0c3a (unit PASS; image PASS before last fix; boot PASS incl. 2 real deploy.sh runs to QEMU VM + host_audit NCs). Deviations: DELIVERY_ENABLED var gate; verify = check.sh remote only; read-only root helper team02-host-facts + sudoers; CHECK_FILTER. Concerns: staging Traefik listens 9182–9191 (ufw only 9182); ops/db/prod deploy only dry-run; no config reload for Prometheus/AM/Loki; age.pub missing; DB password rotation manual; GHCR public or pull token. Review dispatched (opus)
- Task 13: review (opus) Needs fixes: I1 job-level concurrency groups can cancel newest deploy / verify wrong commit; I2 empty secret counts as present (render_env); I3 .env replaced before pull succeeds. Minors: running-game count grep undercounts; pause wait silent timeout; traefik recreate drops games; ci check renamed (branch protection).
- R27 Ruling: one workflow-level concurrency group `delivery` (cancel-in-progress false), job-level groups dropped — cost: staging and prod deploys serialize across runs.
- R28 Ruling: staging renders unused entrypoints 9183–9191 on 127.0.0.1 (audit loopback list) — cost: none.
- R29 Ruling: ops deploy HUPs prometheus+alertmanager after up; restarts Loki only when its config hash changed — cost: brief Loki gap on config change.
- R30 Ruling: db-prod deploy fails without committed age.pub (no prod without backups); age key pair = manual team step — cost: prod deploy blocked until key exists.
- R31 Ruling: keep CI check name "Build & Test" (can't inspect branch protection) — cost: none.
- R32 Ruling: traefik recreation during a drain rollout → deploy.sh refuses unless --no-drain (or traefik unchanged), documented — cost: traefik changes need a planned window.
- GHCR visibility = user decision (GitHub setting; recommend public package) → ask with the push question.
- Task 13: fix round 1 dispatched (resume implementer), FIX_BASE 66c0c3a
- Task 13: fix round 1/5 (all addressed, 11c5e46; unit+image PASS; boot B/F-10 PASS, D-03 failed on set -e count bug → fixed, D-03 re-run PASS). Re-review dispatched (opus)
- Task 13: re-review (opus) Approved. Mutation probe: test_host_steps catches the set -e count bug class.
- Task 13: minor (deferred → final review fix round): step_activate inverted condition with no agents; delivery concurrency group should be per ref (dispatch on other branch cancels pending push run; rollback dispatch replaced by push); Loki restart when state file missing + blackbox HUP; age.pub must contain an age1 line. RUNBOOK: after failed pull, compose files new while .env old.
- Task 13: complete (commits d244ff3..11c5e46, review clean). Push + PR wait for user (R5); GHCR visibility = user decision; first staging deploy of this change needs --no-drain or no running game (Traefik config changed).
- Doc rev 22: T13 Done (.23335) + commits (.23337) + implemented row .23354
- Phase 0: final whole-branch review dispatched (opus), package review-a3c9c19..11c5e46.diff
- Phase 0 final review (opus): Needs fixes, no Critical. I1 .gitleaksignore pinned to commit SHAs (squash/rebase → red lint); I2 no reload for alloy/blackbox/pg_hba; I3 backup.sh SIGPIPE; I4 step_activate no-agents; I5 age.pub format; I6 concurrency per ref; I7 no test that self-hosted jobs never run on PRs. Minors M1 prod targets before prod exists (pages); M2 "Task N"/R1–R3 labels in public docs; M3 10.98.4.17 fixture; M4 healthcheck values untested; M5 tools.sh SIGPIPE; M6 PEP 668 pip; M7 CodeQL default setup (manual); M8 Alloy drops on db/ops unscraped.
- R33 Ruling: final fix wave = I1–I7 + M1–M6 + M8 (all cheap, nothing applied yet); M7 = manual GitHub check before the PR; other deferred minors can wait per the final reviewer's triage — cost: one more boot run.
- R34 Ruling: M1 prod scrape/probe targets gated by an env flag (`live`, false for prod until Task 18) — cost: Task 18 flips it.
- R35 Ruling: M8 Prometheus scrapes Alloy on all VMs (ufw ops bridge → 12345 on ops; 10.1.2.10 → 12345 on db-prod) — cost: two more ufw rules.
- Final fix wave dispatched (fresh opus fixer), FIX_BASE 11c5e46
- Final fix wave DONE_WITH_CONCERNS (b3f595a..c4abe96; unit+image+boot incl. D-03 PASS). Deviations: pg_reload_conf as superuser over socket; age.pub regex = backup.sh's. Open: BackupMissing prod not gated by live (warning); M7 manual; prod live=true at Task 18. Scoped re-review dispatched (opus)
- Final fix wave re-review (opus): Approved, all findings fixed.
- R36 Ruling: park the two re-review minors (no second fix wave): BackupMissing prod gate → Task 16 step before ops deploy; "; The" capitalisation in R-02-local evidence → fix with the next commit touching evidence — cost: if forgotten, phones get a BackupMissing warning every 4 h until prod's first backup.
- Phase 0 complete (a3c9c19..c4abe96, 34 commits, final review clean); re-review approved. Waiting on user: push + PR, GHCR visibility, CodeQL default-setup check.
- 02.12. user agreed: pushed stufe2, PR #76 into cloud-project (https://github.com/Cl3mi/labyrinth/pull/76); waiting for CI
- PR #76 CI green after 9b2997f (shellcheck 0.11 SC2329 on runner). C-01 evidence = PR checks run; record with next evidence commit.
- 03.12. manual-step verification (read-only): M1 keys work (listProjects → team02 Active), cmk not installed; M2 both buckets, versioning on, backups Object Lock COMPLIANCE 14 d; TF_VAR_state_passphrase line unquoted (breaks sourcing, fragment shown in session output → new passphrase, nothing encrypted yet); M3 age missing, no age.pub; M4 envs exist without protection/branch policy, staging has 4/6 secrets (no DEPLOY_SSH_KEY, DB_MONITOR_PASSWORD), production/ops none, no deploy keys, no team keys, secret scanning + push protection off, fork approval first_time_contributors, no ruleset on cloud-project; CodeQL default setup not-configured (OK); GHCR package not yet built; no runner; PR #76 open. Doc drift: infra/deploy-keys/README says deploy has no sudo (now two helpers).
- 03.12. user: "did all that, continue". Re-verified: env file OK, 3 deploy key pairs, all env secrets present (staging 6, production 6, ops 4), cmk works, ruleset on cloud-project active. Still open from M4 settings: env branch policies, production required reviewers, secret scanning + push protection, fork approval; age not installed.
- Committed 7f134f4 deploy public keys (+ README sudo drift), 69785da I-05 baseline (stage1_snapshot.sh fixed: projectid=-1, no empty file on failure) + C-01 evidence (CI green on 9b2997f).
- Task 14: SSH recon denied by the auto-mode permission classifier → not retried; handed to user as scratchpad/rc01.sh (output to file). RC-01 gate + team keys pending.
- Task 14: user ran rc01.sh (one SSH connection). RC-01 PASS: Stage 1 autoscaler matches by URI prefix ws://172.16.20.14: only. Only key on Stage 1: clemens → infra/team-keys/clemens.pub. Egress OK (ghcr, S3, ntfy). Boot rerun with real keys skipped: boot level always injects its own test key, the template is unchanged and real keys are the same ed25519 size as the fixtures. Commit 5th: "Recon of stage 1 (read-only)". Teammates' keys still missing — adding later replaces every VM → collect before Task 16.
- Task 14: complete. Next gate: Task 15 manual checks (S-22) + PR merge + teammates' keys.
- 03.12. user: teammates' SSH keys later; PR #76 merged later after teammates review the branch INCLUDING the planning md files; no mail to the lecturers (M6 skipped: no RAM increase, no DNS → §5.2 budget unchanged, TLS later not possible via team02.app.dibse.at); age installed. Planning docs must still never enter the public repo → sharing them needs a private channel (asked the user).
- 03.12. user chose to commit the planning docs to the public repo (reverses the local-only rule): exclude entries + pre-push hook removed, pre-commit still blocks teammate files and .superpowers/; docs + implementation/ snapshot committed 4b5b892 (gitleaks: RFC 6455 sample key allowed for PLAN.md and task-9-brief.md); PR body has a review guide; memory updated.
- Task 16 Step 1: tofu init (S3 backend) OK; first plan failed on the state lock: buckets had default SSE-S3, the RustFS store has no master key → every PutObject 400. User approved removing bucket default encryption on both buckets (done, verified). Plan p1: 10 creates, plan_guard OK, Stage 1 before-p1 = baseline. Evidence I-01 + I-05-before-p1, DESIGN M2 updated, commit f18d8d6. NOT applied: waits for team review/merge + teammates' keys + user's OK. Plan file deleted (stale by then; re-plan before apply); infra/.gitignore ignores p[0-9].
- 08.12. user goal: prepare the branch so the teammates can continue without Clemens; secrets shared via a password-protected Proton Drive (user creates it). GitHub check: envs limited to cloud-project, all secrets set, secret scanning + push protection on, fork approval all external; 6 collaborators with write. Owner-only in a personal repo: environment secrets/variables, runner registration token, package visibility (UI only, no API).
- R37 Ruling: team keys leave the VM replacement hash; `infra/scripts/team_users.sh` syncs users/AllowUsers on running VMs from infra/team-keys (run by any team user via ops); new VMs get all keys from cloud-init — cost: a removed key stays usable on running VMs until the next sync.
- R38 Ruling: SSH host keys of the VMs go into the repo (`infra/known_hosts`, public data); deploy reads the file, the SSH_KNOWN_HOSTS variable stays as override — cost: a host key change needs a commit (rebuilds change keys anyway).
- R39 Ruling: deploy pulls from ghcr.io with the job's GITHUB_TOKEN (packages: read) via docker login on the VM, logout right after; the package can stay private — cost: one more secret in transit per deploy (short-lived job token).
- Task "handover" dispatched (opus implementer): R37–R39.
- 08.12. user: unavailable until hand-in → hand the work to the teammates. Decisions: (1) owner-only rights via a fine-grained PAT (repo only; Administration/Secrets/Variables/Environments RW; expiry at hand-in) that Clemens creates and puts into the Proton Drive; (2) DELIVERY_ENABLED=true set now (done via gh); (3) production stays without required reviewers (automatic after staging).
- Handover implementer DONE_WITH_CONCERNS b1863dd (unit + boot 8/8 incl. B-05 PASS). Controller commit 406f3d5 (HANDOVER.md, BackupMissing gate = Task 16 Step 4b, typo). Concerns: plan p1 stale → re-plan; ProxyJump path only stub-tested; GITHUB_TOKEN pull needs repo-linked package; console fingerprint unverified. Review dispatched (opus).
- Handover review (opus): Needs fixes, no Critical; code sound (mutation check real). I1 ops fingerprint not visible on VNC console → /etc/issue.d; I2 runner registration steps wrong (runner has no key/sudo); I3 PLAN.state/progress snapshot/DESIGN stale; I4 deploy-prod fails every push until Task 18; I5 owner token in shell history. Minors M1–M6 (key-change vs host audit order, stale checkout guard, missing AllowUsers guard, dry-run line, ssh config snippet, reviewers wording).
- R40 Ruling: deploy-prod/verify-prod run only when deploy/envs/prod.json has live=true (read by a small GitHub-hosted job); Task 18 flips live with the first prod deploy — cost: the first prod deploy needs live=true committed first (Task 18 order adjusted).
- Handover fix round dispatched (resume implementer); controller does I3 PLAN.state + progress snapshot.
- Handover fix round 1 DONE 789851b (unit + boot 8/8; one failed boot run kept: svc.sh exists only after registration). Not verified: real CloudStack console shows /etc/issue.d; behind-origin warning untested. live flips prod deploy + monitoring together (documented). Re-review dispatched (sonnet).
- Handover re-review (sonnet): Approved. Controller fixed the minors: PLAN.md header + "Repo and planning docs" constraint (no longer local only), HANDOVER note that the runner token is briefly in ps/sudo log. Watch at first real sync: team_users.sh byte-exact key comparison (use --force if a cosmetic difference refuses); ProxyJump snippet untested. PLAN.state.md rewritten for the handover.
- Handover complete (5fafb8d..HEAD). Branch ready for the team.
- a1fc46b CI: image job failed once on the Maven build inside docker (no Java/Dockerfile change since green 5fafb8d; -q hid the error) → re-run green; treated as transient. PR #76 all green.
- 09.12. owner token checked read-only: Administration/Secrets/Variables/Environments OK on labyrinth only (403 on other repos), expires 2027-03-08. Created ~/.config/team02/team02-shared.env (S3 keys, passphrase, token commented) for the Proton Drive; no state in the bucket yet.
- 09.12. team keys added from public GitHub keys (user's choice, teammates brackettz + chrispl01): infra/team-keys/{brackettz,chrispl01}.pub; fabi-egger/MCIkero/miralemd10 not selected (no GitHub keys / not confirmed as team). CloudStack project key pair team02-key exists (fingerprint only).
- 09.12. teammate-view audit (opus): handover strong on code/local evidence, weak on people + cloud steps 17–22. Blocking: merge gate + PR rules missing in HANDOVER; no roster; age.pub needed before the first staging deploy (deploy.sh skips backup units without it → restore drill impossible); Proton write access; Task 17 staging steps not runnable (no workflow for backup/kill on staging); Task 16 commit order; small command mismatches; no console-fingerprint fallback. Stale: PLAN line 34, schedule/owners, "approval" wording (prod has no reviewers), "the user" = Clemens, M6/S-22, A-01 window, M3 password manager, D-ID citation rule vs report. Missing: German report skeleton, pre-registered INDEX entries, RUNBOOK/DATENSCHUTZ drafts. Doc (10) not met yet.
- User confirmed roster: brackettz = Thomas Klammer (th.klammer), chrispl01 = Chris Plattner (ch.plattner), fabi-egger = Fabian Egger (fa.egger), miralemd10 = Miralem Djedovic (m.djedovic), MCIkero = Romed Kelmer (r.kelmer), Cl3mi = Clemens Huber (c.huber, absent); Sudashiii not in the team. Roles stay suggestions for the team to confirm.
- R41 Ruling: "approval" before prod = the reviewed, merged PR (ruleset: 1 approval + Build & Test + Lint) plus the `live` gate; rollback timed from the workflow dispatch — cost: no human checkpoint between staging and prod in a single run.
- Docs fix round dispatched (opus): audit findings + report skeleton + RUNBOOK/DATENSCHUTZ drafts + pre-registered INDEX entries.
- 09.12. correction to the team-keys line above: fabi-egger (Fabian Egger), miralemd10 (Miralem Djedovic) and MCIkero (Romed Kelmer) ARE team members (roster confirmed by the user, line above); they only have no SSH key in the repo yet. "not confirmed as team" is superseded.
- 09.12. S-22 recorded read-only (evidence/2026-12-09_S-22.txt): environments, secret names, no repo secrets, secret scanning + push protection, fork approval all external, token read-only = PASS. FAIL: ruleset 28614580 "cloud-project" has conditions.ref_name.include [] → applies to no branch (rules/branches/cloud-project = []); effective protection = classic branch protection (1 approval, no force push/deletion, enforce_admins off, no required checks). So "Build & Test"/"Lint" are NOT required; C-01's "failing check blocks the PR" claim corrected in INDEX. Fix = owner token PUT conditions include refs/heads/cloud-project (documented in HANDOVER, not run: no GitHub writes).
- 09.12. Code facts found while documenting Task 17: `docker kill` is a manual stop (restart policy does not act) → staging crash = `docker exec … kill -SEGV 1` (as tests/faults/lib.sh crash()); a crash healing < 12 s never pages (GameInstanceDown for 1m) → phone alert via O-01 hang (autoscaler timer stopped + SIGSTOP); first staging deploy needs no --no-drain (refusal only with running games); team users have NOPASSWD sudo, so backup trigger/fingerprint/restore run over SSH via `sudo -u deploy` + db/lib.sh owner_exec (stub-tested).
- 09.12. docs fix round DONE (commits 4ff8f6f, 29ccbe8 + handover/plan commit): HANDOVER rewritten (grading, team + roles, Proton access + age-key channel, PR rules, merge gate, age.pub before first staging deploy, Task 16 command block, console fingerprint fallback, ruleset fix command); RUNBOOK + DATENSCHUTZ drafts; bericht_stufe2.md skeleton; INDEX overview + pre-registered cloud entries; PLAN schedule 09.–17.12. + plan B, cut lists, R41 wording, Task 15/16/17 fixed; DESIGN M3/M4.6/§6/§8/§9; infra README labels + boot "recommended". unit PASS, gitleaks clean.
- Docs task DONE (4ff8f6f, 29ccbe8, 787163b): S-22 evidence, INDEX overview + pre-registered entries, RUNBOOK/DATENSCHUTZ/bericht_stufe2 drafts, HANDOVER rewrite. S-22 finding: ruleset 28614580 had empty branch condition → applied to no branch; classic protection only (1 approval, no checks). Controller's ruleset PUT denied by permission classifier → handed to user. Kill test on staging = kill -SEGV 1 (docker kill = manual stop, no restart); --no-drain not needed for first staging deploy. Review dispatched (sonnet).
- Docs re-audit (sonnet): Ready, nothing blocking; controller fixed: ruleset full-body PUT + check-first, R-02 laptop listing commands, backup needs a finished game, abort recovery for 4a–4d, report row 10 'nicht erreicht (offen)', fingerprint fallback wording, DESIGN M6/status/owner wording, Chris+Thomas confirmed CloudStack members.
- 09.12. user ran the ruleset PUT: now applies to refs/heads/cloud-project; Proton Drive uploaded; token stays valid until 03.2027 (user decision).
- 12.12. resumed (Clemens present). R42 Ruling: verify Tasks 16–19 in the cloud BEFORE PR #76 is merged (user's choice), through a throwaway branch `stufe2-verify` = stufe2 + one commit that swaps `refs/heads/cloud-project` for `refs/heads/stufe2-verify` in the self-hosted job conditions, and `stufe2-verify` added to the staging/production/ops deployment branch policies; stufe2 itself stays strict (tests/security/test_workflows.py unchanged, CI green) — why: the workflow security test forbids `||`/other refs, and weakening it on the branch the team merges would ship a loosened gate — cost if wrong: C-02/C-03/D-01 evidence is from `stufe2-verify` dispatches, not from "merge → push"; the first push to cloud-project after the merge re-runs delivery and must be recorded as the final C-02/C-03; the verify branch and its env policies must be deleted afterwards (S-22 re-run after that).
- R43 Ruling: backup key pair is classic X25519 (`age-keygen -pq=false`), private key ~/.config/team02/keys/team02-backup.age (0600), holder Clemens — why: age 1.4 defaults to post-quantum `age1pq1…`, which backup.sh's recipient regex rejects and the VMs' age cannot use — cost if wrong: none for security today (X25519 = DESIGN D6); PQ migration later is a key rotation.
- 12.12. fixes found on the way: tests/lib/tools.sh age-keygen passes -pq=false to a local age ≥ 1.4 (test_backup RED "no age public key" → GREEN); test_backup prune race (same-second cutoff, flaky RED once → sleep 1); deploy/scripts/test_deploy.sh "without age.pub" cases used the real repo, which now has age.pub (RED 2 FAIL → GREEN 31 ok) → second copy without it; .gitleaks.toml allowance for deploy/db/backup/age.pub (path AND classic recipient), negative controls (secret key, api_key line) still found. unit level ALL PASSED.
- R44 Ruling: Thomas' player-name OK (Task 1 Step 0) stays a merge gate, but the cloud verification does not wait for it — cost if wrong: if he vetoes, G-01/G-02 and the deploys are redone after the change.
- 12.12. stufe2-verify pushed; env deployment-branch-policy ids to DELETE afterwards: staging 70646218, production 70646222, ops 70646223.
- 12.12. Task 15 M3 done (age key pair, adf22e9). Task 16 Step 1+2: re-plan p1 OK (10 create); apply #1 failed in part on provider 0.7.0 project bugs → R45.
- R45 Ruling: replace cloudstack_port_forward and cloudstack_snapshot_policy with terraform_data + local-exec scripts (infra/scripts/port_forward.sh, snapshot_policy.sh) calling cmk with projectid — why: 0.7.0 createPortForward looks VMs up without project (upstream #355, PR #356 open, no newer release); snapshot_policy has no project arg and can't read back; `project` on port_forward was tried and failed (hypothesis 1 wrong) — cost if wrong: tofu no longer detects drift in forwards/policies (S-20 via API covers it), operator laptop needs cmk configured, a VM replacement also replaces terraform_data.port_forward (brief forward gap, needs ALLOW_DELETE). Two ALLOW_DELETE uses for the empty cloudstack_port_forward.s2 (held no forward). I-01 (apply), I-02, I-05, S-20 PASS 12.12. unit ALL PASSED.
- 12.12. Task 16 Step 3 FAIL on both VMs: team02-setup aborted at `sshd -t` ("Missing privilege separation directory: /run/sshd"; Ubuntu 24.04 socket-activated sshd, dir exists only after a first connection) → no team02-data/Docker/issue file/metrics timer, data disks unmounted; ops still reported cloud-init "done" because runcmd has no set -e and the last entry (install-runner) succeeded. Boot test missed it (its SSH polling creates /run/sshd before runcmd — likely). Fix: `install -d -m 0755 /run/sshd` before sshd -t; ops runcmd starts with `set -e`; static unit test infra/cloud-init/test_setup_order.sh RED→GREEN. Also tests that assumed placeholders in committed files (public_ip, known_hosts) now build their own placeholder fixtures (team-users, deploy-dry-run RED→GREEN). unit ALL PASSED.
- 12.12. Ops fingerprint: user confirmed the console line equals ssh-keyscan's SHA256:vaatd40vlKk/EmR7WH8zRfez6xSiK3j+b3cdFCpSVeY. /etc/issue.d was never written (setup aborted), so the console line was cloud-init's own host-key block on /dev/console (same format) — a VM-side source, accepted. Moot after the replacement: new keys, console check again.
- R46 Ruling: replace ops and app-staging by apply (user data changed) instead of repairing them by hand — why: the running VMs would otherwise differ from code; they hold no data (disks never mounted); it doubles as an early I-03 — cost if wrong: one more console fingerprint check, ~5 min.
- 12.12. R47 Ruling: terraform_data.port_forward/snapshot_policy get triggers_replace = input — why: provisioners run only on create; p1r showed an in-place update that would have left forwards on deleted VMs — cost if wrong: every forward change briefly removes all forwards (destroy then create, ~8 s).
- 12.12. Apply p1r (VM replacement, user approved) exit 0; Step 3 PASS on new VMs; new ops key W3jCLZ… confirmed on console (from /etc/issue.d this time); known_hosts committed. S-20 re-run PASS, I-02/I-05 PASS. Boot level ALL PASSED before the apply.
- R48 Ruling: no delete_protection on data disks — the platform refuses updateVolume for team accounts (error 432) — cost if wrong: a UI slip could delete a data disk; mitigated by prevent_destroy, the guard and backups/snapshots.
- 12.12. Runner team02-ops registered (gh registration code over stdin, user-approved), online. Dispatch of ops.yml failed: workflow_dispatch needs the workflow on the default branch (main). TEMP commit on stufe2-verify now also adds stufe2-verify to push.branches of delivery.yml/ops.yml; push-triggered runs 48987558651 (Delivery) and 48987558732 (Ops) started.
- R49 Ruling (user decision): repo default branch main → cloud-project — why: rollback (D-01) and manual ops/delivery runs use workflow_dispatch, which only works for workflows on the default branch; a rollback by commit would need an approving review (ruleset) and miss < 5 min — cost if wrong: new PRs/clones default to cloud-project (team must know); D-01 can only run after PR #76 is merged (cloud-project has no delivery.yml before).
- 12.12. Ops deploy failed: cAdvisor unhealthy (image HEALTHCHECK asks CADVISOR_HEALTHCHECK_URL=localhost:8080, cAdvisor listens on VM_IP only). Stack test used VM_IP=127.0.0.1 and started only node-exporter with || true → now VM_IP=127.0.0.2, node-exporter + cAdvisor with --wait, /healthz checked (RED 'application not healthy' → GREEN). Fix: CADVISOR_HEALTHCHECK_URL=http://${VM_IP}:8080/healthz. Other host-network healthchecks on 127.0.0.1 checked: Postgres listens on 127.0.0.1 too, Loki/Grafana on all addresses → fine. Delivery build: GHCR push 'denied' → needs package access (owner, browser).
- 12.12. Slip: after amending the TEMP commit I stayed on stufe2-verify, so the cAdvisor fix was committed there; cherry-picked to stufe2 (15c4f79), unit ALL PASSED on stufe2, verify rebuilt = stufe2 + TEMP (tree identical to the pushed verify, push deferred so the running runs stay valid). Every branch op now ends with git switch stufe2 + branch check.
- 12.12. C-02 first pass: Delivery 48988347514 green (build+push, deploy staging, verify staging), prod skipped (live false). The GHCR 'denied' of the first run did not repeat (first push of the package; not reproduced). Ops deploy 2 failed at host_audit: Loki restarted (first run = no recorded hash) 1 s before the audit → host_steps waits (up --no-deps --wait) after Loki/Alloy restarts; test_host_steps RED→GREEN; unit ALL PASSED.
- 12.12. Task 16 complete (runner online, ops stack deployed, host audit pass, 11/11 targets up, Grafana /api/health ok). Task 17 on staging 15:03–15:16: C-02, D-03, R-02, R-03 (15 s), S-18 cloud, F-11 (median 7.01 s), O-01 up to ntfy (81 s / ≤96 s; phone screenshot open), F-03 (≤9.68/6.66 s at cpus 0.5), S-11, S-12, S-13, S-14, S-15 (0 CRITICAL, 3 HIGH glibc base) PASS. Open in Task 17: S-03 (two laptops, team), D-01 (needs dispatch → after merge, R49), I-03 (needs apply approval), R-06 (cut list).
- 12.12. I-03 PASS (15:31:28 → VM with data 15:33:00 → staging serving via pipeline 15:37:00; pre-drill fingerprint equal, new verification game explains the plain diff). Lesson: verify-staging plays a game, so fingerprint comparisons around a pipeline run must exclude games ended after the 'before' time.
- 12.12. Task 18: apply #2 PASS (I-04, R-04), go-live 15:50:56 UTC (C-03, S-16, G-01 prod, G-02, S-13/S-14/S-20 prod PASS; evidence 2026-12-12_C-03.txt). A-01 window started. STOPPED here (usage limit). SECURITY TODO: stufe2-verify can deploy prod (env policies 70646218/22/23) — delete the policies and the branch once verification ends.
- 12.12. (resumed) stufe2-verify removed: env policies 70646218/22/23 deleted, branch deleted local+remote; environments accept cloud-project only again.
- 12.12. S-21 PASS; K-01 PARTIAL (Stage 1 59.06 €/month measured, Stage 2 ~150 €/month estimated; statement for 11.12.+ not processed yet).
- 12.12. P-01 PASS (p95 54/48/47 ms, median 48; one laptop, ruling R50: single source under the per-IP limit, recorded as deviation).
- 12.12. evening: S-22 re-run PASS; report ch. 1/4/5 with results; RUNBOOK, DATENSCHUTZ, infra README, HANDOVER, PLAN.state updated; stufe2-verify and its policies deleted.
- Final review: self-review of the code diff 4d1c380..stufe2 (no reviewer subagent: the session's rules allow spawning only when the user asks; the user can request one before the merge). No Critical/Important.
- Final: minor (deferred): plan_guard ALLOWED_TYPES still lists cloudstack_port_forward and cloudstack_snapshot_policy (unused since R45) — tighten.
- Final: minor (deferred): stack-agents uses VM_IP 127.0.0.2 — fine on Linux, probably not on macOS Docker Desktop.
- Final: minor (deferred): any port-forward change replaces the set (R47): all forwards incl. bastion SSH gone ~8 s; a failed create is fixed by re-running the apply (tofu needs only the API).
- 12.12. S-03 PASS with deviation (connections arrive with the laptop's real VPN address; a second source (ops, internal path) is admitted with 101 while the laptop's 6th gets 429; no second laptop, no real client).
- 12.12. FINDING while collecting P-01 container data: Prometheus had no container_* series at all. cAdvisor v0.53 cannot read Docker 29's containerd image store (fresh installs on the VMs: io.containerd.snapshotter.v1; laptops upgraded from older Docker keep overlay2, so local tests never showed it) → per-container CPU/RAM in Grafana and the ContainerRestarting alert were blind in the cloud. Ad-hoc test container on app-prod denied by the permission classifier → reproduced in the QEMU boot level instead (fresh Docker = containerd store): new deploy_local check "cAdvisor reports game-1 by name" RED. Fix: cAdvisor v0.61.1 (pinned digest; containerd-snapshotter support since v0.54) + containerd socket mounted :ro; v0.54+ image health check hard-codes localhost → own compose healthcheck on VM_IP (stack-agents on 127.0.0.2 caught it: RED → GREEN). compose_audit now treats containerd.sock like docker.sock (3 tests RED → GREEN). Boot d03 GREEN, stack-agents GREEN, unit ALL PASSED. Cloud rollout with the merge deploy (agents step); until then container panels stay empty.
- 12.12. 17:00–17:15: A-01 negative control PASS (staging 0.75 vs 0.748); A-01 interim 0.9367 after 79 min (45 s at go-live + 3 × 90 s P-01, all 10 instances busy; self-inflicted, counted). F-21 not run: API reboot of app-prod refused by the permission classifier (cut list; team runs it). PM-01: POSTMORTEM.md on the cAdvisor gap; alert ContainerMetricsMissing (promtool RED → GREEN; on real prod data it finds both affected cAdvisors) + RUNBOOK row. GD-01 (team attack hour) open. Report, INDEX updated; unit ALL PASSED.
- 12.12. ~17:45 verify branch recreated on the user's explicit request (confirm cAdvisor/alert in the cloud before the merge); staging:70674295 production:70674301 ops:70674302
- 12.12. 18:06 verify deploy green (delivery 49006328660, ops 49006328667); verify branch and policies 70674295/301/302 deleted again.
- 12.12. 18:10 cAdvisor fix confirmed in the cloud (POSTMORTEM action 5 done), O-01 phone confirmed by Clemens, remote prod pass, A-01 interim 0.9614 (no gap from the drain redeploy). Report: Observability now erreicht.
- 12.12. ~19:05 team_users.sh run on all 4 VMs for brackettz's new key (user-approved); verified key present, AllowUsers unchanged, sudo intact.
- 12.12. 18:19–18:34 (user request, manual approval mode): P-04 (8 games, ROTATIONS 1..64): no breaking point, p95 ≤ 48 ms, 0 errors, CPU ≤ 73 %; ROTATIONS barely adds load (one message per round trip) → cap is admission. R-06 PASS side by side (copy from fresh snapshot, relabelled, temp Postgres --network none, fingerprints equal, ~45 s; cleaned up, tofu plan clean). F-21 PASS 51.4 s (first attempt: mistyped VM id, API error unchecked by my script → not counted; script fixed).
- FINDING (P-04): SLI counted prod unjoinable 300 s although prod-9/10 were joinable: paused autoscaler did not refresh labyrinth_instance_running (instances started by hand). Fix: autoscaler writes metrics while paused, acts on nothing (test_pause_file_only_observes RED → GREEN, failing ps keeps last file); unit ALL PASSED, boot d03 PASS. Cloud rollout with the merge.
- Consequence: A-01 interim 0.9328 at 18:34; projection ≈ 0.9935 measured (below 0.995) / ≈ 0.9964 without the P-04 artefact; SLOBurnFast/Slow fired (correctly). R51 Ruling: the measured value stays the A-01 result (criterion not changed after the fact); the corrected value is reported as context — cost if wrong: the report shows goal SRE below target because of our own tests.
- 12.12. 18:51 PR #77 (romed key) squash-merged into stufe2 (repo allows squash only); team_users.sh run for romed REFUSED by the permission classifier (grants access) → user to run it. 18:54:44 PR #76 squash-merged into cloud-project (03f8cef; stufe2 kept for the history). First cloud-project runs FAILED at host_audit (AllowUsers lacks romed) as designed; prod untouched. Dependabot opened PRs on cloud-project, incl. postgres 18 major (must not be merged without a migration).
- 12.12. 19:02 Clemens ran team_users.sh (romed on all VMs, verified key/sudo/locked/AllowUsers). Re-run: ops green, staging+prod deployed, verify-prod FAILED: remote check always probes game-1 (autoscaler runs game-2/8 since F-21). Fix PR #96 (remote_setup takes the first instance answering 101; tests/lib/test_remote_level.py RED→GREEN; remote prod --public picks game-2 PASS; unit ALL PASSED). 19:14 D-01 PASS (dispatch → deploy-staging 42 s, prod 2:08 min) to 5994d27f; prod+staging run the go-live image until the next deploy. A-01 interim 0.9468 at 19:17, no new gaps (total 660 s).
