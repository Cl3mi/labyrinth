# Deploy

How the Stage 2 stacks reach the VMs. Everything here runs from the team's
self-hosted GitHub Actions runner on the ops VM, over SSH as the `deploy` user
(no Docker or sudo for the runner itself).

| Path | What |
|---|---|
| `app/`, `db/`, `ops/`, `agents/` | Compose stacks (game host, database, monitoring, per-VM agents) |
| `envs/<env>.json` | Non-secret values per environment (ports, addresses, names) |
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
  `production`, required reviewer) → verify prod. One deploy per environment at a
  time (`concurrency`, never cancelled midway).
- `.github/workflows/ops.yml` (push to `cloud-project` touching `deploy/ops/**` or
  `deploy/agents/**`, or manual): `deploy.sh ops`.
- `.github/workflows/codeql.yml`, `.github/dependabot.yml`: code scanning and weekly
  dependency PRs into `cloud-project`.

Self-hosted jobs run only for pushes to `cloud-project` and manual runs on it,
never for pull requests, and only when the repository variable
`DELIVERY_ENABLED` is `true`. They check out the pushed commit, never PR code.

## What a deploy does

`deploy.sh staging|prod <sha256:digest> [--no-drain]`, per VM (prod: db-prod, then
app-prod):

1. render the VM's env file locally (umask 077) with `render_env.py`; staging and
   prod refuse a `public_ip` that is not an IP address (the committed placeholder
   `s2-ip-unset` stays until the network exists);
2. copy `deploy/` and the server's migrations to `/home/deploy/labyrinth` and the env
   file to `.env` (0600; the database VMs also get `db/.env` for the backup units);
3. agents up → Postgres up → migration job (`db/migrate.sh`) → monitor password
   (`db/set_monitor_password.sh`) → Traefik;
4. app VMs: the autoscaler pause file `/etc/labyrinth/autoscaler.pause` is set,
   stopped game containers are recreated on the new image without starting them
   (`up -d --no-start --no-deps`), so every container on the host is on the
   deployed digest; on a first deploy the minimum is started;
5. running ones are replaced by `rollout.py` (default: drain; `--no-drain`: two at a
   time without waiting);
6. units through `sudo team02-install-units`: the autoscaler
   (`/opt/labyrinth/autoscaler/`, configuration `/etc/labyrinth/autoscaler.env`
   with `COMPOSE_DIR`), and backup and prune where the database runs once
   `db/backup/age.pub` is committed;
7. `host_audit.sh` per VM.

A trap removes the pause file, the local rendered files and the SSH master
connections, also on failure or interrupt. Services are always started by name:
a plain `docker compose up -d` is never used on an app VM, so staging never starts
game-2..10.

## GitHub environments, secrets and variables

Only **environment** secrets, no repository secrets. Values never go into the repo.

| Environment | Secrets | Variables |
|---|---|---|
| `staging` | `DEPLOY_SSH_KEY`, `DB_OWNER_PASSWORD`, `DB_APP_PASSWORD`, `DB_MONITOR_PASSWORD`, `S3_ACCESS_KEY`, `S3_SECRET_KEY` | `SSH_KNOWN_HOSTS` |
| `production` (required reviewers) | `DEPLOY_SSH_KEY`, `DB_OWNER_PASSWORD`, `DB_APP_PASSWORD`, `DB_MONITOR_PASSWORD`, `S3_ACCESS_KEY`, `S3_SECRET_KEY` | `SSH_KNOWN_HOSTS` |
| `ops` | `DEPLOY_SSH_KEY`, `NTFY_TOPIC`, `GRAFANA_ADMIN_USER` (never `admin`), `GRAFANA_ADMIN_PASSWORD` | `SSH_KNOWN_HOSTS` |
| repository | – (the build job uses the built-in `GITHUB_TOKEN` with `packages: write`) | `DELIVERY_ENABLED` (`true` once the runner is registered) |

- `DEPLOY_SSH_KEY`: the private half of the environment's deploy key (public halves
  in `infra/deploy-keys/`; the key works only from 10.1.2.10 and only for commands).
- `SSH_KNOWN_HOSTS`: one line per VM of the environment, keyed by VM name, e.g.
  `app-staging ssh-ed25519 AAAA...` (`ssh-keyscan` on ops after the VM booted,
  checked against the VM's console). Host keys are always checked.
- The game image must be pullable by the VMs: make the GHCR package
  `labyrinth-server` public (the repository is public), or the VMs need a pull
  token.

## Local tests

- `deploy/scripts/test_deploy.sh` (level unit): `deploy.sh --dry-run` step order,
  trap, refusals.
- `deploy/scripts/test_rollout.py` (level unit): the rollout decisions, including a
  spoofed idle duplicate of an instance in a game (F-07).
- `tests/boot/deploy_local.sh` (level boot, D-03): two real deploys onto the QEMU
  boot VM through a local registry and the fake lobby, the host audit and its
  negative controls.
