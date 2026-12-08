# Deploy

How the Stage 2 stacks reach the VMs. Everything here runs from the team's
self-hosted GitHub Actions runner on the ops VM, over SSH as the `deploy` user
(no Docker or sudo for the runner itself).

| Path | What |
|---|---|
| `app/`, `db/`, `ops/`, `agents/` | Compose stacks (game host, database, monitoring, per-VM agents) |
| `envs/<env>.json` | Non-secret values per environment (ports, addresses, names, `live`) |
| `scripts/render_env.py` | Renders a VM's env file: values + secrets from the environment |
| `scripts/deploy.sh` | Deploys one environment (`staging`, `prod` by image digest, or `ops`) |
| `scripts/host_steps.sh` | The steps that run on a VM (called by `deploy.sh` over SSH) |
| `scripts/rollout.py` | Replaces running game containers: idle ones first, a busy one after 600 s |
| `scripts/ssh_lib.sh`, `scripts/with_deploy_key.sh` | SSH as deploy: key, known hosts, one master connection per VM |
| `../tests/security/host_audit.sh` | Audit of a VM after a deploy; any deviation fails the deploy |
| `../tests/levels/remote.sh` | `tests/check.sh remote <env> [--public]`: smoke, probe, lobby entry (+ a game on staging) |

## Pipelines

- `.github/workflows/ci.yml` (GitHub-hosted, every push and PR to `main` and
  `cloud-project`): unit level, lint (hadolint, shellcheck, yamllint, actionlint,
  gitleaks, Stage 1 identifiers), Python tests, OpenTofu, promtool/amtool, compose
  config + audit, image level (build, smoke, full game, Trivy CRITICAL) and the
  DB role test. Each job runs `tests/check.sh` (or a named part of it with
  `CHECK_FILTER`), so a failure is reproduced locally with the same command.
- `.github/workflows/delivery.yml` (push to `cloud-project` touching the server or
  the app/db/agents stacks, or a manual run with an optional digest for a
  rollback): build and check the image once, push
  `ghcr.io/cl3mi/labyrinth-server:<sha>`, then by **digest**: deploy staging →
  verify staging (`tests/check.sh remote staging`) → deploy prod (environment
  `production`, no approval step) → verify prod. The prod jobs run only when the
  job `prod-gate` reads `"live": true` from `envs/prod.json` of the pushed commit
  (`tests/security/test_workflows.py` keeps that guard); until then every run ends
  after staging. One delivery run per branch at a time
  (workflow-level `concurrency` group `delivery-<ref>`, never cancelled midway), so
  a verify job always checks its own run's deploy. GitHub keeps at most one run
  waiting per group, and a newer one replaces it: **a rollback dispatch that waits
  behind a running delivery is replaced by a newer push to `cloud-project`** (and
  the other way round). After dispatching a rollback, check that its run actually
  starts; if it was replaced, dispatch it again once the running delivery ends.
- `.github/workflows/ops.yml` (push to `cloud-project` touching `deploy/ops/**` or
  `deploy/agents/**`, or manual): `deploy.sh ops`.
- `.github/workflows/codeql.yml`, `.github/dependabot.yml`: code scanning and weekly
  dependency PRs into `cloud-project`.

Self-hosted jobs run only for pushes to `cloud-project` and manual runs on it,
never for pull requests, and only when the repository variable
`DELIVERY_ENABLED` is `true` (it is). They check out the pushed commit, never PR
code. Until the runner on ops is registered, these jobs wait in the queue; GitHub
cancels a job that waited 24 h. A deploy also needs the VM's host key in
`infra/known_hosts`: a run that started before that commit fails at the first SSH
connection. So after registering the runner and committing `known_hosts`, re-run
the delivery (Actions → Delivery → Run workflow on `cloud-project`) and the ops
workflow once.

## What a deploy does

`deploy.sh staging|prod <sha256:digest> [--no-drain]`, per VM (prod: db-prod, then
app-prod):

1. render the VM's env file locally (umask 077) with `render_env.py`; staging and
   prod refuse a `public_ip` that is not an IP address (the committed placeholder
   `s2-ip-unset` stays until the network exists);
2. copy `deploy/` and the server's migrations to `/home/deploy/labyrinth` and the env
   file to `.env.new` (0600); every image it names is pulled with it, and only then
   it becomes `.env` (the database VMs also get `db/.env` for the backup units). A
   failed pull (a wrong digest, a registry outage) removes `.env.new`: the running
   `.env`, and the autoscaler working from it, stay as they were;
3. agents up (Alloy restarted when its configuration file changed) → Postgres up
   and its configuration re-read (`pg_reload_conf()`, so a changed `pg_hba.conf`
   applies; a `pg_hba.conf` with errors fails the deploy) → migration job (`db/migrate.sh`) → monitor password
   (`db/set_monitor_password.sh`) → Traefik. **A drain deploy never recreates
   Traefik while a game runs**: if its image or configuration changed (compose
   configuration hash differs from the container's), the deploy stops, because
   recreating it cuts every game's connection at once. Deploy such a change with
   `--no-drain` in a maintenance window (or when no game runs);
4. app VMs: the autoscaler pause file `/etc/labyrinth/autoscaler.pause` is set,
   stopped game containers are recreated on the new image without starting them
   (`up -d --no-start --no-deps`), so every container on the host is on the
   deployed digest; on a first deploy the minimum is started;
5. running ones are replaced by `rollout.py` (default: drain; `--no-drain`: two at a
   time without waiting);
6. units through `sudo team02-install-units`: the autoscaler
   (`/opt/labyrinth/autoscaler/`, configuration `/etc/labyrinth/autoscaler.env`
   with `COMPOSE_DIR`), and backup and prune where the database runs. Without a
   committed `db/backup/age.pub` that holds an age public key line (`age1` and
   58 characters, bare or as age-keygen's `# public key:` line) prod is refused
   before any VM is touched;
   staging deploys without backup units and a warning;
7. `host_audit.sh` per VM.

`deploy.sh ops` brings the ops stack up, then Prometheus, Alertmanager and the
blackbox exporter re-read their configuration (SIGHUP) and Loki is restarted when
its configuration file changed (hash kept in `.state/` on the VM; also when no hash
is recorded yet): the deploy overwrites bind-mounted files in place, and Compose
does not recreate a container when only such a file changed; these services read
them only at start or on SIGHUP. Alloy on every VM follows the same hash rule.

Prometheus scrapes and probes an environment only when its `envs/<env>.json` has
`"live": true` (`render_targets.py`, run by `deploy.sh ops`). Before an
environment's VMs exist every target would be down, and TargetDown,
NoFreeInstance and the SLO burn alerts would page for something nobody can play
on yet. Prod is committed with `"live": false`. The same flag gates the prod
deploy jobs, so both switch on with one commit: after the prod VMs exist, commit
`"live": true` together with prod's `public_ip`, `deploy/db/backup/age.pub` and
the prod VMs' lines in `infra/known_hosts`. The push deploys prod (delivery) and
renders its targets (ops workflow); prod's probe alerts can fire for the few
minutes until its first deploy is through. If that deploy fails, set `live` back to
`false` (stops both) until it is fixed.

On staging the Traefik entry points beyond the instance count (9183–9191) listen on
127.0.0.1 only (`GAME_BIND_N` from `render_env.py`); prod uses all ten.

A trap removes the pause file, the local rendered files and the SSH master
connections, also on failure or interrupt. Services are always started by name:
a plain `docker compose up -d` is never used on an app VM, so staging never starts
game-2..10.

## GitHub environments, secrets and variables

Only **environment** secrets, no repository secrets. Values never go into the repo.

| Environment | Secrets | Variables |
|---|---|---|
| `staging` | `DEPLOY_SSH_KEY`, `DB_OWNER_PASSWORD`, `DB_APP_PASSWORD`, `DB_MONITOR_PASSWORD`, `S3_ACCESS_KEY`, `S3_SECRET_KEY` | `SSH_KNOWN_HOSTS` (optional) |
| `production` (no required reviewers) | `DEPLOY_SSH_KEY`, `DB_OWNER_PASSWORD`, `DB_APP_PASSWORD`, `DB_MONITOR_PASSWORD`, `S3_ACCESS_KEY`, `S3_SECRET_KEY` | `SSH_KNOWN_HOSTS` (optional) |
| `ops` | `DEPLOY_SSH_KEY`, `NTFY_TOPIC`, `GRAFANA_ADMIN_USER` (never `admin`), `GRAFANA_ADMIN_PASSWORD` | `SSH_KNOWN_HOSTS` (optional) |
| repository | – (the jobs use the built-in `GITHUB_TOKEN`: `packages: write` to push, `packages: read` to pull) | `DELIVERY_ENABLED` (already `true`; the deploy jobs still need the registered runner) |

In this personal repository only the owner may set environment secrets and
variables or create a runner registration token. Teammates do that with the
fine-grained token kept on the team's shared drive (e.g. `gh secret set NAME
--env staging`, `gh variable set ...`), never with a token in the repo.

- `DEPLOY_SSH_KEY`: the private half of the environment's deploy key (public halves
  in `infra/deploy-keys/`; the key works only from 10.1.2.10 and only for commands).
- Host keys: the committed `infra/known_hosts` (one line per VM keyed by VM
  name, e.g. `app-staging ssh-ed25519 AAAA...`; written by
  `infra/scripts/collect_host_keys.sh` after an apply or rebuild, see
  `infra/README.md`). `with_deploy_key.sh` uses the environment variable
  `SSH_KNOWN_HOSTS` instead when it is set and not empty, and refuses when
  neither has an entry. Host keys are always checked; a rebuilt VM needs a new
  `known_hosts` commit before its next deploy.
- The game image may stay private: the deploy jobs have `packages: read` and
  pass their `GITHUB_TOKEN` (`GHCR_TOKEN`) and `github.actor` (`GHCR_USER`) to
  `deploy.sh`. On each VM the activate step runs `docker login ghcr.io
  --password-stdin` with the token on stdin over SSH (never in a command line,
  an env file or the log), pulls, and runs `docker logout ghcr.io` right after,
  also when a pull fails. The token is the job's own and expires with the job.
  The package must grant this repository read access, which it has when this
  repository's workflow pushed it (package settings → "Manage Actions access").
  Without `GHCR_TOKEN` the pull is anonymous (public package).

## Local tests

- `deploy/scripts/test_deploy.sh` (level unit): `deploy.sh --dry-run` step order,
  trap, refusals; the registry login through a stub `ssh` (token only on the
  activate step's stdin); the host key source of `with_deploy_key.sh`.
- `deploy/scripts/test_host_steps.sh` (level unit): the host steps with stubbed
  docker, including login before the pulls and logout after them on success and
  failure.
- `deploy/scripts/test_rollout.py` (level unit): the rollout decisions, including a
  spoofed idle duplicate of an instance in a game (F-07).
- `tests/boot/deploy_local.sh` (level boot, D-03): two real deploys onto the QEMU
  boot VM through a local registry and the fake lobby, the host audit and its
  negative controls.
