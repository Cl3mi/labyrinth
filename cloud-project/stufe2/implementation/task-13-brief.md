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
  4. **deploy-prod:** `environment: production`, required reviewers.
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
- [ ] **Step 5:** `actionlint` clean. Then, after the user agrees: push `stufe2` and open the PR into `cloud-project` → CI green on the PR. Delivery jobs only start after the merge; with no runner yet, cancel them then. Evidence `C-01` (CI run URL).
- [ ] **Step 6: Commit** `"Delivery pipeline: deploy by digest, migration job, drain rollout, host audit"`


---

## Controller notes for this dispatch (override the text above where they conflict)

- **Stop before the push.** Do Step 5's `actionlint` (and every local check), but do NOT push, do NOT open a PR, and do NOT change GitHub settings. The user decides that later. No GitHub API calls that write anything. The C-01 evidence stays open.
- **No cloud contact:** no CloudStack API, no SSH to cloud hosts, no tofu against the real backend, no S3, no ghcr.io push, no lobby. `deploy.sh`, `host_audit.sh` and `remote.sh` are tested locally:
  - `deploy.sh` with a dry-run/print mode, and/or against local targets. A local "host" can be a container with sshd or one of the Task 12 QEMU boot VMs (`tests/boot/boot_local.sh app-staging`), if feasible on this laptop: 6 CPUs, ~10 GB RAM, one VM at a time.
  - `host_audit.sh` against a Task 12 boot VM: pass on a clean host, plus a negative control (e.g. an extra listening port, or `.env` mode 0644 → fail).
  Say in the report exactly what was tested locally and what can only be proven on staging.
- **Workflows:**
  - actionlint-clean;
  - pin actions by full commit SHA with a version comment;
  - minimal `permissions:` per job;
  - self-hosted jobs carry the `if:` guard from the plan and never check out PR code.
  - Validate `ci.yml` locally as far as possible: actionlint, and run each job's commands by hand or with `act` if it's available cheaply. Not a requirement.
  - Keep the existing Client test, coverage and line-count steps of `ci.yml` intact.
- **Gaps from earlier tasks that deploy.sh (or render_env) must close:**
  - **Autoscaler** (`/etc/labyrinth/autoscaler.env`): it calls `docker compose` without `-f`/`--env-file`, so deploy must provide `COMPOSE_DIR` plus a `.env` in that dir. The code lives in `/opt/labyrinth/autoscaler/`. The pause file `/etc/labyrinth/autoscaler.pause` is set during the rollout and removed in the trap. If those paths are root-owned from cloud-init, check `infra/cloud-init/` and use what exists; if anything needs root, it goes through `sudo /usr/local/sbin/team02-install-units` (installs `labyrinth-*.service|timer` from `/opt/labyrinth/units/` only), or report it as a concern.
  - **Agents:** `ALLOY_ENV`, `ALLOY_VM` and `VM_IP` set per host (Alloy uses host networking on `${VM_IP}:12345`).
  - **Ops:**
    - `render_webhook_url.sh` runs before `compose up` (the ntfy topic is a secret);
    - `/srv/data/alertmanager-secret` exists;
    - `render_targets.py` output is deployed.
  - **DB:** `DB_MONITOR_PASSWORD` is a secret, set through `deploy/db/set_monitor_password.sh`.
  - **Staging:** a plain `up -d` must not start game-2..10. Deploy names the services, or uses a profile.
  - **render_env:** refuses a non-IP `public_ip` (placeholder `s2-ip-unset`) for staging and prod.
  - **F-07 follow-up:** `rollout.py --dry-run`, given a lobby with a spoofed idle duplicate of an in-game instance, does not pick it. Add a test (the fault catalogue left this check to this task). Update INDEX F-07.
  - **Secrets:** they come from GitHub environment secrets. List every secret name the workflows expect, in the report and in `deploy/README` (or similar), so the user can create them in Task 15. Never commit values.
- **Task 12 minors to fold in** (cheap, since nothing is applied yet):
  - in `infra/README.md:154`, say the lock file has zh: hashes for all release platforms;
  - `infra/cloud-init/install-units.sh`: set `PATH=/usr/sbin:/usr/bin:/sbin:/bin` and `umask 022` at the top, and copy the source as deploy (e.g. `runuser -u deploy -- tar -C "$src" -cf - . | tar -C "$stage" -xf - --no-same-owner`) so root never reads deploy-planted hardlinks;
  - renumber the duplicate "# 2." in `infra/cloud-init/setup.sh`.
  If you touch cloud-init, re-run `tests/check.sh boot` (about 10 min).
- **Public repo hygiene:** never cite DESIGN.md, PLAN.md or REVIEW*.md, or decision IDs (D7, D10, …), in committed files. No secrets. Stage files explicitly.
- **Before the commit:** `tests/check.sh unit` → PASS. Also run `tests/check.sh image` if `ci.yml`'s image job changed how it is invoked, and `boot` if cloud-init changed. Add a CHANGELOG entry.
