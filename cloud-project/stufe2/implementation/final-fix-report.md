# Final fix wave (Phase 0 whole-branch review) — report

Branch `stufe2`, FIX_BASE 11c5e46. Nothing pushed, no cloud contact, no secrets.

## Commits
- b3f595a Secret scan: allowances by path and value instead of commit SHAs (I1)
- 173f922 Deploy and CI hardening: config reloads, guards, workflow test (I2–I7, M3–M6)
- 31ddc02 Monitoring: targets only for live environments, Alloy on every VM (M1, M8)
- 59e5002 Docs: public evidence and changelog readable without the plan (M2 + CHANGELOG)
- c4abe96 Evidence: boot tests and D-03 after the final review fixes

## Per item
**I1** `.gitleaksignore` removed; `.gitleaks.toml` = `[extend] useDefault` + per-rule
`[[rules.allowlists]]` for `generic-api-key` with `condition = "AND"` (path regex AND
exact secret regex). Finding on the way: gitleaks 8.28 ignores `condition = "AND"` in
the *global* `[[allowlists]]` (path alone then allowlisted the whole file); the per-rule
form honours AND. Proofs (gitleaks 8.28.0 pinned image):
- `gitleaks dir` on a clean export of the tracked tree (no .gitleaksignore): "no leaks found", rc 0
- `gitleaks git --redact --exit-code 1 .` (history): "no leaks found", rc 0; same scan
  with the config moved away: "leaks found: 3" (the three accepted ones)
- squash simulation (clone, `reset --soft a3c9c19`, one commit): history scan rc 0
- planted secrets: `API_KEY="…"` in deploy.sh, two in test_redaction.sh (allowlisted
  file, other value), the RFC sample key in prometheus.yml (allowlisted value, other
  path): all 5 reported, rc 1.
  (A plain `gitleaks dir .` on the working directory reports ignored files under
  tests/out/ and .superpowers/ — not tracked, unchanged behaviour.)

**I2** `host_steps.sh`: helpers `changed_since_deploy`/`record_deployed` (hash in
`.state/<name>.sha256`). Alloy restarted in `step_agents` when deployed and its config
changed or no hash recorded; Loki uses the same helper and now also restarts when no
hash is recorded (the deferred minor "Loki restart when state file missing").
Blackbox: SIGHUP together with Prometheus/Alertmanager. Postgres: after `db up`,
`docker compose exec -T postgres psql -U postgres -c 'SELECT pg_reload_conf()' -c
'SELECT count(*) FROM pg_hba_file_rules WHERE error IS NOT NULL'`; non-zero error count
fails the step before the migration. **Deviation:** not via `owner_exec` —
labyrinth_owner is not superuser and has no EXECUTE on `pg_reload_conf()` (it would
fail with permission denied); the superuser over the container socket (peer, as
`set_monitor_password.sh` already does) is the only role allowed. `test_host_steps.sh`
extended: Alloy first run/unchanged/changed/not deployed; db reload order up → reload →
migrate; pg_hba errors → exit 1, no migration; blackbox HUP; Loki first run restarts.
Mutation probes (blackbox removed; I4 reverted) turn the test red.

**I3** `backup.sh`: `toc=$(owner_exec -i pg_restore -l <dump)` then `grep -q … <<<"$toc"`
(a pg_restore failure now has its own message). Same class fixed:
`test_deploy.sh` (`grep … | grep -q .` → `grep -qh`, was a false-negative risk),
`tests/debug/collect.sh` ×2 (`[ -n "$(docker ps …)" ]`), `tests/lib/tools.sh` k6
version check, `tests/levels/full.sh` sink log (`| head -1` → captured + `grep -m1`).
Left: `| grep -q` inside `vm "…"` strings (boot.sh:156, assert_host.sh:65) run in the
VM's default shell without pipefail; `bash -c "… | grep -q"` in kill_container.sh has
no pipefail either; `grep -m1 … || true` pipelines are guarded.
`tests/backup/test_backup.sh` run directly: PASS.

**I4** `{ [ $# -gt 0 ] && ! docker compose -p agents … pull --quiet "$@"; }` + test
"activate without agents": rc 0, .env replaced, only the stack pulled.

**I5** `deploy.sh`: prod refused unless age.pub has a line matching
`^(# public key: )?age1[02-9ac-hj-np-z]{58}$`. Note: bech32 charset (subset of the
`[0-9a-z]` in the ruling) and age-keygen's `# public key:` form also accepted, because
`backup.sh` accepts exactly these (otherwise a valid key file would be refused at
deploy but work in backup, or the reverse). Test fixture now the age README example
recipient (public). Refusal tests: `age1short0`, valid key + `x`, `AGE-SECRET-KEY-1`,
empty file; bare recipient accepted.

**I6** `delivery.yml` `group: delivery-${{ github.ref }}`, `ops.yml`
`group: ops-${{ github.ref }}`; deploy/README.md: a waiting rollback dispatch can be
replaced by a newer push on the same ref (check it starts, re-dispatch).

**I7** `tests/security/test_workflows.py` (auto-discovered by `unit`, check
`python-tests/security`): for every job with `self-hosted` in runs-on, no
pull_request / pull_request_target / workflow_run trigger, `if:` contains
`github.ref == 'refs/heads/cloud-project'` and `github.event_name != 'pull_request'`,
and no `||`. Negative-control fixtures (inline YAML): each forbidden trigger, list
form `on: [push, pull_request]`, missing ref, missing PR exclusion, `||`, string label;
hosted-only workflow with PRs passes. Repo: ≥ 5 self-hosted jobs checked (5 found).

**M1 (R34)** `deploy/envs/*.json` `"live"`: prod false, staging true, local true.
`render_targets.py` renders nothing for a non-live env (missing key = KeyError, so
every env file must decide); ops' own targets stay. NoFreeInstance/SLO recording rules
only produce a prod series from prod probe series, GameInstanceDown/ContainerUnhealthy
need prod probes/node textfile — so none can fire without prod targets. deploy/README
says how to flip it after the first prod deploy. Tests: committed prod → no prod
target in any job; prod+staging → only staging + ops; flag toggles; missing flag error.

**M2** "Task N" in CHANGELOG, INDEX.md (incl. headings "## Local end-to-end and fault
tests", "## Infrastructure as code, local boot tests", "## Delivery pipeline") and the
2026-11-29 evidence headers replaced by descriptive labels; S-02 "R1–R3" → "Risk 1–3".
`git grep -E '\bTasks? ?[0-9]+'` over committed docs/code: 0 hits.

**M3** `IP=10.98.250.250` (+ comment "synthetic"); still matched by the Alloy mask
`10\.98\.(\d+\.\d+)`. `test_redaction.sh` run directly: rc 0.

**M4** `test_compose_audit.py::test_game_healthcheck_values`: game-1..10 exactly
interval 5s, timeout 2s, start_period 60s, start_interval 1s, retries 3 (shipped values
equal the requested ones; nothing differed). Mutation interval 10s → red.

**M5** `mvn25`: `jv=$(java -version 2>&1 || true)` then grep.

**M6** All five `pip install --user` fallbacks → `--user --break-system-packages`
(no new action to pin).

**M8 (R35)** render_targets alloy job: app-prod, db-prod (separate DB VM with
`alloy: true`, which is when deploy.sh runs Alloy there) and ops (`env=ops`). Staging:
no Alloy (deploy.sh runs none there, `alloy: false`) → no target, no rule. Cloud-init
ufw: ops `12345 from 172.30.84.0/24`, db-prod `12345 from 10.1.2.10` (only when the env
has `alloy`). `assert_host.sh` / `host_audit.sh` expected rules updated; the old
"no 12345 rule on ops/db-prod" assertion inverted to an exact expected rule per VM
(ops: bridge, app-prod/db-prod: 10.1.2.10, staging: none). Plan test asserts the
rules; mutation (ops rule removed) → `tofu test` red. Note: changes the user data of
ops and db-prod (hash → replacement), harmless as neither exists yet.

## Verification
- `tests/check.sh unit` → ALL PASSED (20261202T193458Z), 25 checks incl. tofu, workflows, host-steps, deploy-dry-run.
- `tests/check.sh image --only` → ALL PASSED (20261202T193718Z).
- `deploy/agents/alloy/test_redaction.sh` rc 0; `tests/backup/test_backup.sh` PASS.
- `tests/check.sh boot` → ALL PASSED (20261202T194230Z): boot-b01-ops 92s, boot-b02-app 68s,
  boot-b03-db 61s, boot-f10-no-data-disk 143s, boot-f10-foreign-disks 98s,
  boot-b04-staging-1g 167s, boot-d03-deploy-staging 252s (D-03 includes the real
  `host_steps.sh db staging` with pg_reload_conf + pg_hba error check: "database up and
  migrated (staging)"). New ufw rules asserted on ops and db-prod.
- Evidence scrub: no `10.98.x.y`, gitleaks clean. No s2t- containers or qemu left; temp files removed.

## Open / notes
- BackupMissing{env="prod"} (warning, `for: 26h`) is not gated by `live`: it will fire
  26 h after the ops stack starts if prod is not deployed by then. Not a page
  (warning); could be gated with `and on() count(up{job="node",env="prod"}) > 0`.
- M7 (CodeQL default setup vs. codeql.yml) = manual GitHub check before the PR.
- Prod `live` must be set to true after the first prod deploy (verify prod green), then the ops workflow run.
