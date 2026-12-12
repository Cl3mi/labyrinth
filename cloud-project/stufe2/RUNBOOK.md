# Stage 2 runbook

How to operate Stage 2: reach the VMs, check health, react to alerts, deploy,
roll back, back up and restore, add or remove people, and the step-by-step
staging proof (PLAN Task 17). **Updated 12.12.2026 after the first applies:**
the staging proof (§8, except S-03 and D-01), backup and restore (§7), the VM
replacement (§12) and the prod go-live were run against the cloud on 12.12.
(evidence in `evidence/INDEX.md`); each procedure still marked *untested* has
only been checked against the code, not run against the cloud. Whoever runs one first fixes this file where it
was wrong (that is test D-02).

Start at `HANDOVER.md` for the team, deadlines and the order of work.

Contents:
1. [Who to ask](#1-who-to-ask)
2. [Reaching the VMs](#2-reaching-the-vms)
3. [Is it healthy?](#3-is-it-healthy)
4. [Alerts: where they go, what each means, what to do](#4-alerts)
5. [Deploy](#5-deploy)
6. [Rollback](#6-rollback)
7. [Backup and restore](#7-backup-and-restore)
8. [Staging proof (Task 17), step by step](#8-staging-proof-task-17)
9. [Team members (SSH, Grafana)](#9-team-members)
10. [Runner: register again](#10-runner-register-again)
11. [Rotate a secret](#11-rotate-a-secret)
12. [Replace a VM](#12-replace-a-vm)
13. [Cutover to Stage 2 and back](#13-cutover)
14. [Known traps](#14-known-traps)

Placeholders: `<s2-ip>` is the Stage 2 public IP (`public_ip` in
`deploy/envs/staging.json`; 172.16.20.22 since 12.12.); `<you>` is your file name in
`infra/team-keys/`; `<repo>` is the absolute path of your checkout.

## 1. Who to ask

| Topic | Who |
|---|---|
| Roles and people of the team | `HANDOVER.md` → "Team" |
| Platform problems (CloudStack, VPN, S3 endpoint) | Stefan Gschirr (platform contact named in the course); check the platform news page first |
| Why something was built the way it is | `implementation/progress.md` (rulings R1–R41 with their cost), `implementation/IMPLEMENTED.md`, `DESIGN.md` |
| Owner-only GitHub actions | whoever holds the owner token from the Proton Drive (`HANDOVER.md` → "Owner-only GitHub actions") |

## 2. Reaching the VMs

- VPN on (`netbird up`). Your key is in `infra/team-keys/<you>.pub` and synced
  to the VMs (section 9).
- Add the `~/.ssh/config` block from `infra/README.md` ("SSH from your laptop").
  It checks host keys against `infra/known_hosts` and jumps through ops:

  | Alias | VM | Address |
  |---|---|---|
  | `team02-ops` | ops (bastion, runner, monitoring) | `<s2-ip>`:22 |
  | `team02-app-staging` | staging: app + its own Postgres | 10.1.2.30 |
  | `team02-app-prod` | prod game containers | 10.1.2.20 |
  | `team02-db-prod` | prod Postgres | 10.1.2.21 |

- Your user has passwordless sudo on every VM. Docker needs `sudo docker …`
  (your user is not in the `docker` group). The deploy files live in
  `/home/deploy/labyrinth/` (owner `deploy`, mode 0600 env files): run anything
  that needs them as `sudo -u deploy …`.
- If SSH fails: CloudStack UI → Compute → Instances → VM → View console. There
  is no password user, so the console only shows boot output; recovery of a new
  VM is "replace it with tofu" (section 12).

## 3. Is it healthy?

| What | How |
|---|---|
| Grafana dashboards | `http://<s2-ip>:3000` (VPN), your personal account (section 9) |
| The game, from your laptop | `tests/check.sh remote staging --public` (probe, smoke, a full game, lobby entry); `tests/check.sh remote prod --public` (no game on prod: real players may be waiting) |
| The lobby | `curl -s https://mgmt.dvl.spalx.dev/servers` lists `Team02 Staging #1` (`ws://<s2-ip>:9182`) and, once prod is live, `Team02 Prod #N` (`ws://<s2-ip>:9082…`) |
| Last deploys | GitHub → Actions → "Delivery" and "Ops stack"; the run summary names the image digest |
| The runner | GitHub → Settings → Actions → Runners: `team02-ops` "Idle" (owner view; teammates see it through queued jobs starting) |
| Containers on a VM | `ssh team02-app-staging sudo docker ps -a` |
| Firing alerts | Grafana → Alerting, or the ntfy app |

## 4. Alerts

All alerts go from Alertmanager on ops to one private ntfy.sh topic
(`NTFY_TOPIC`, in the note on the Proton Drive). Subscribe in the ntfy app
(server `ntfy.sh`, the topic name). A notification shows only alert name,
severity, environment and instance. Critical alerts go out 5 s after firing,
warnings after 30 s; a repeat comes every 4 h while it fires; a "resolved"
message follows. `NoFreeInstance` suppresses the SLO burn alerts of the same
environment.

| Alert | Severity | Means | Do |
|---|---|---|---|
| `GameInstanceDown <env> <instance>` | critical | for 1 min the WebSocket handshake through Traefik fails while the autoscaler reports the container as running: a hung or broken game behind a working proxy | `ssh team02-app-<env> sudo docker ps -a`; logs `sudo docker logs --tail 200 <container>`; the autoscaler restarts a container unhealthy for 30 s; if it does not recover, `sudo docker restart <container>`; if every instance is down, check Traefik (`sudo docker ps --filter name=traefik`) |
| `NoFreeInstance prod` | critical | for 2 min no prod instance is joinable (in the lobby as `LOBBY` and answering) | check the lobby and `GameInstanceDown`; the autoscaler should start one (up to 10); if Stage 2 prod is broken, players still have Stage 1 |
| `SLOBurnFast prod` | critical | the error budget burns > 14.4× (1 h and 5 min windows) | same as `NoFreeInstance`; note the time for A-01 (platform outage? see DESIGN §6 rule) |
| `SLOBurnSlow prod` | warning | burns > 6× (6 h and 30 min) | look at the availability panel; find the instance that drops out |
| `ContainerUnhealthy <env> <instance>` | warning | a running container failed its healthcheck for 2 min (the autoscaler did not heal it) | logs of that container; restart it; check memory (`docker stats`) |
| `ContainerRestarting <env> <container>` | warning | > 3 restarts in 15 min (prod/ops, where cAdvisor runs) | logs; a crash loop after a deploy → roll back (section 6) |
| `ContainerMetricsMissing <env> <instance>` | warning | cAdvisor answers but has reported no container for 15 min: container CPU/RAM panels are empty and `ContainerRestarting` cannot fire | `sudo docker logs --tail 20 agents-cadvisor-1` on that VM ("failed to identify the read-write layer" = it cannot read Docker's image store: check the cAdvisor version and the containerd socket mount in `deploy/agents/compose.yml`); redeploy the agents |
| `PostgresDown <env>` | warning | the exporter cannot log in to Postgres: games run on but results are not recorded and a crashed game cannot be restored | `ssh team02-db-prod sudo docker ps -a` (staging: app-staging); `sudo docker logs labyrinth-postgres`; data volume mounted? (`findmnt /srv/data`) |
| `TargetDown <env> <instance>` | warning | Prometheus cannot scrape a target for 5 min (VM down, exporter stopped, ufw) | is the VM running (CloudStack UI)? `sudo docker ps` on it; for prod targets also check `live` in `deploy/envs/prod.json` |
| `DiskAlmostFull <env> <instance>` | warning | root disk or `/srv/data` over 80 % for 10 min | `sudo du -xh --max-depth=1 /srv/data`; Docker logs are capped (30 MB per container); Loki keeps 7 d; Prometheus has a size limit |
| `BackupTooOld <env>` | warning | the last successful backup is older than 26 h | `sudo systemctl status labyrinth-backup.service`, `sudo journalctl -u labyrinth-backup.service -n 50` on the DB VM; run it again (section 7) |
| `BackupMissing <env>` | warning | no backup metric at all for 26 h on a VM that exists (backups never ran, or `age.pub` missing so the deploy installed no backup units) | `ls /etc/systemd/system/labyrinth-backup.*` on the DB VM; is `deploy/db/backup/age.pub` committed? redeploy |
| `LobbySpoofing <env>` | warning | lobby entries with our names point to other addresses for 5 min | nothing breaks (we never stop a game because of lobby data); note it for the report |
| `LogsDropped <env>` | warning | Loki refused log lines or Alloy rate-limited a container (a log flood) | find the noisy container in Grafana; logs of that time are incomplete |

## 5. Deploy

- **Normal deploy:** merge a reviewed PR into `cloud-project`. A push that touches
  the server or `deploy/` starts "Delivery": build and check the image, deploy
  staging, verify staging, then (only if `deploy/envs/prod.json` has
  `"live": true`) deploy and verify prod. Changes under `deploy/ops/`,
  `deploy/agents/` or `deploy/envs/` also start "Ops stack".
- **By hand:** Actions → Delivery (or Ops stack) → Run workflow → branch
  `cloud-project`.
- **Drain:** prod replaces game containers only when they are empty (or after
  10 min, then the game continues from its snapshot). `no_drain` (a tick box in
  Run workflow) replaces two at a time without waiting.
- **Traefik changes:** a deploy that would recreate Traefik while a game runs
  refuses ("Traefik would be recreated … deploy with --no-drain"), because that
  cuts every game. Run it with `no_drain` in an announced window, or when no
  game runs. On a fresh VM nothing runs, so the first deploy needs no flag.
- Only one delivery runs per branch at a time; a newer push replaces a waiting
  (not a running) run.

## 6. Rollback

*Untested on the cloud; tested locally as D-03.* Time it the first time (D-01).

1. Find the previous good digest: Actions → Delivery → the last green run before
   the bad one → Summary → line `Image: ghcr.io/cl3mi/labyrinth-server@sha256:…`.
2. Actions → Delivery → Run workflow → branch `cloud-project`, `digest` =
   `sha256:…` (only that part), tick `no_drain` → Run.
3. Check that this run is the one that runs (a newer push would replace it while
   it waits), and that `deploy-staging` (and `deploy-prod`, if live) are green.
4. The deploy's host audit checks that every game container runs that digest.

The rollback skips the build; it deploys the old image with the deploy files of
the current `cloud-project`. If the deploy files themselves are the problem,
revert the commit in a PR instead.

## 7. Backup and restore

What exists: every night at 03:00 (Vienna) `labyrinth-backup.service` on the DB
VM (app-staging for staging, db-prod for prod) cleans up old rows, dumps the
database without the snapshot rows, encrypts the dump with the team's age
public key (`deploy/db/backup/age.pub`) and uploads it to
`s3://team02-backups/<env>/<UTC time>.dump.age`. Object Lock keeps every version
for 14 days; nobody can delete it earlier, not even with our own key. Daily
volume snapshots at 03:30 (keep 7) come from tofu.

The age **private** key (`team02-backup.key`) is the only way to read a backup.
It stays on team laptops and in the team's private channel (HANDOVER), never on
a VM, in git or in a chat.

Your laptop needs: the env file loaded (S3 keys), the ssh config from section 2,
the private key file, `age` and `aws` (or Docker: `tools/restore_from_laptop.sh`
falls back to pinned containers).

**Run a backup now** (staging; for prod use `team02-db-prod`):
```sh
ssh team02-app-staging sudo systemctl start labyrinth-backup.service   # waits until done
ssh team02-app-staging sudo journalctl -u labyrinth-backup.service -n 30 --no-pager
aws --endpoint-url https://s3.cloud.dibse.at s3 ls s3://team02-backups/staging/
```

**Fingerprint of the database** (one line per table: name, rows, md5 over all
rows; compare before and after a restore):
```sh
ssh team02-app-staging "sudo -u deploy bash -c 'source /home/deploy/labyrinth/db/lib.sh && load_env DB_OWNER_PASSWORD && owner_exec -i psql -qtAX -v ON_ERROR_STOP=1'" < tools/db_fingerprint.sql
```
This runs `tools/db_fingerprint.sql` as `labyrinth_owner` inside the Postgres
container, with the password read from the env file on the VM (never on a
command line). The command was checked against stubs, not yet on a VM.

**Restore** the newest backup into staging (prod: `prod … team02-db-prod`):
```sh
. ~/.config/team02/env
tools/restore_from_laptop.sh staging latest ~/path/to/team02-backup.key team02-app-staging
```
It downloads the object, decrypts it on your laptop (only a complete, authentic
decryption continues), and streams the plain dump over SSH into
`restore.sh` on the VM, which restores it in one transaction (on any error the
database is unchanged). `game_snapshot` comes back empty by design; a game
running at that moment is marked aborted when its server restarts. A specific
object instead of `latest`: its name under `staging/`, e.g.
`2026-12-11T0200Z.dump.age`.

For prod, announce it first: a restore replaces the result tables.

## 8. Staging proof (Task 17)

Prerequisites: Task 16 done (staging deployed by the pipeline with backup units,
i.e. `age.pub` was committed before that deploy), your key synced, the ssh
config, the env file, the age private key, the real game client, a phone with
the ntfy app. Write each result into its evidence file
(`evidence/<YYYY-MM-DD>_<ID>.txt`: commands, UTC start and end, git SHA, image
digest, raw output, PASS/FAIL against the criterion in `evidence/INDEX.md`) and
the result line into INDEX. Scrub VPN addresses (`10.98.x.y`) and player names
before committing.

A small helper for the timing steps, in your laptop shell (the WebSocket
handshake through Traefik, as the monitoring probe does it; prints `101` when
the game answers):
```sh
S2=$(python3 -c 'import json; print(json.load(open("deploy/envs/staging.json"))["public_ip"])')
probe() { curl -s -o /dev/null -w '%{http_code}' --max-time 2 -H 'Connection: Upgrade' -H 'Upgrade: websocket' -H 'Sec-WebSocket-Version: 13' -H "Sec-WebSocket-Key: $(head -c 16 /dev/urandom | base64)" "http://$S2:9182/game"; }
probe; echo
```
(curl waits up to 2 s after the `101`, so take the time *before* the probe that
succeeded, as the loops below do.)

**Step 1, C-02 / D-03:** the first pipeline run that reaches staging (after the
runner is registered) must be green end to end: `deploy-staging` (ends with the
host audit, which checks every game container's digest) and `verify-staging`.
Save the run URL and digest. Then from your laptop:
`tests/check.sh remote staging --public`.

**Step 2, S-03 (two laptops):** play one game with the real client on staging
first (connect to `Team02 Staging #1`). Then laptop A:
```sh
k6 run -e TARGET=$S2 -e PORT=9182 -e OTHER_PORT=none -e CONNECTIONS=6 -e HOLD=60 loadtest/k6/flood.js
```
(no k6 installed: `bash -c 'source tests/lib/tools.sh; k6 run …'` uses the pinned
image). While A holds its connections, laptop B:
```sh
python3 loadtest/smoke/protocol_smoke.py --url ws://$S2:9182/game --name-prefix s03-b --timeout 30
```
Pass: A gets at most 5, B's smoke passes. If B is refused too, the per-IP limit
sees one shared address: stop and investigate.

**Step 3, R-02 / R-03 / S-18 (backup and restore drill):**
1. Play one game to the end first (the backup refuses an empty database: it exits
   1 at the cleanup step), then run a backup now (section 7) → a new object under
   `staging/`.
2. R-02 (staging): on your laptop, download and decrypt it and list its contents.
   This proves the backup is complete and readable without touching staging:
   ```sh
   set -a; . ~/.config/team02/env; set +a
   aws --endpoint-url https://s3.cloud.dibse.at s3 ls s3://team02-backups/staging/
   aws --endpoint-url https://s3.cloud.dibse.at s3 cp s3://team02-backups/staging/<object> /tmp/b.age
   age -d -i team02-backup.key /tmp/b.age > /tmp/b.dump
   docker run --rm -i postgres:17 pg_restore -l < /tmp/b.dump | grep -E 'TABLE DATA public (game|player_result)'
   rm /tmp/b.age /tmp/b.dump
   ```
   Pass: both tables listed, `game_snapshot` data not listed. The full restore with
   fingerprints is R-03 below.
3. R-03: fingerprint of staging (save as "before") → drop a table → restore →
   fingerprint again ("after"). Time from the drop to the second fingerprint:
   ```sh
   date -u +%T
   ssh team02-app-staging "sudo -u deploy bash -c 'source /home/deploy/labyrinth/db/lib.sh && load_env DB_OWNER_PASSWORD && owner_exec psql -v ON_ERROR_STOP=1 -c \"DROP TABLE player_result\"'"
   tools/restore_from_laptop.sh staging latest ~/path/to/team02-backup.key team02-app-staging
   # fingerprint command from section 7 → "after"; date -u +%T
   ```
   Pass: `game` and `player_result` lines equal before and after; < 30 min. No
   deploy and no game in between (a game would change the fingerprint).
4. S-18 (cloud): try to delete that object's version, both ways; both must be
   refused (AccessDenied):
   ```sh
   E=https://s3.cloud.dibse.at
   aws --endpoint-url $E s3api list-object-versions --bucket team02-backups --prefix staging/ --query 'Versions[].[Key,VersionId]' --output text
   aws --endpoint-url $E s3api delete-object --bucket team02-backups --key staging/<object> --version-id <id>
   aws --endpoint-url $E s3api delete-object --bucket team02-backups --key staging/<object> --version-id <id> --bypass-governance-retention
   ```

**Step 4a, F-11 (crash, 3 runs):** the JVM crashes as in a real crash. Do not
use `docker kill`: Docker treats it as a manual stop and the restart policy does
not restart the container.
```sh
t0=$(date +%s.%N)
ssh team02-app-staging 'sudo docker exec "$(sudo docker ps -q --filter label=com.docker.compose.service=game-1)" bash -c "kill -SEGV 1"'
until [ "$(probe)" != 101 ]; do sleep 0.2; done            # the crash has taken effect
while :; do t=$(date +%s.%N); [ "$(probe)" = 101 ] && break; sleep 0.2; done
echo "routable after $(echo "$t - $t0" | bc) s"
```
Pass: < 12 s each run. A crash that heals this fast does not page anyone by
design (`GameInstanceDown` waits 1 min); the phone part is Step 4b.

**Step 4b, O-01 (phone alert):** keep the autoscaler from healing first, hang
game-1, wait for the phone:
```sh
ssh team02-app-staging sudo systemctl stop labyrinth-autoscaler.timer
date -u +%T
ssh team02-app-staging 'sudo docker kill --signal=STOP "$(sudo docker ps -q --filter label=com.docker.compose.service=game-1)"'
# wait for "GameInstanceDown staging …" on the phone, note the time (pass: < 2 min), screenshot
ssh team02-app-staging 'sudo docker kill --signal=CONT "$(sudo docker ps -q --filter label=com.docker.compose.service=game-1)"'
ssh team02-app-staging sudo systemctl start labyrinth-autoscaler.timer
```
Wait for the "resolved" message. Do not leave the timer stopped.

If a step in 4a–4d is aborted, restore the normal state before moving on:
`ssh team02-app-staging sudo systemctl start labyrinth-autoscaler.timer`, and check
that Postgres and all game containers run (`docker ps` on the VMs).

**Step 4c, F-03 (staging) idle cold start:** with no game running:
```sh
ssh team02-app-staging sudo docker stop labyrinth-postgres
G1=$(ssh team02-app-staging sudo docker ps -q --filter label=com.docker.compose.service=game-1)
ssh team02-app-staging sudo docker stop "$G1"     # the stop itself is not measured
t0=$(date +%s.%N)
ssh team02-app-staging sudo docker start "$G1"
while :; do t=$(date +%s.%N); [ "$(probe)" = 101 ] && break; sleep 0.2; done
echo "routable after $(echo "$t - $t0" | bc) s"
ssh team02-app-staging "sudo docker inspect -f '{{.State.Health.Status}} {{.State.StartedAt}}' $G1"
ssh team02-app-staging sudo docker start labyrinth-postgres
```
For "healthy < 15 s", poll the health status in a loop like the probe, or read
the health log (`docker inspect -f '{{json .State.Health}}'`). The autoscaler may
start the stopped container on its own between the stop and the start (it
checks every 30 s); if `docker start` reports it already running, repeat. Pass: healthy
< 15 s, routable < 12 s; otherwise the CPU limit goes to 1.0 (a PR changing it
in the app compose file).

**Step 4d, D-01 (rollback):** after a second deploy exists (any later green
run), roll back to the earlier digest (section 6) and time it from clicking
"Run workflow" until `deploy-staging` is green. Pass: < 5 min.

**Step 5, S-11 / S-12:** `flood.js` (as in Step 2 but `CONNECTIONS=200`) and
`malformed.js` (header of `loadtest/k6/malformed.js` for its options) against
`$S2:9182`. As locally: ≤ 5 accepted, the container stays up.

**Step 6, S-13 / S-14 / S-15:** `nmap -Pn -p- $S2` from the VPN (pass before prod:
22, 3000, 9182 open, nothing else); from ops against 10.1.2.30 (INDEX S-14 for
how to get nmap there); `trivy image ghcr.io/cl3mi/labyrinth-server@<digest>` →
0 CRITICAL.

**Step 7, I-03 (VM replacement drill):** see section 12, on staging. Before:
fingerprint; after the redeploy: fingerprint, marker present, time.

**Step 8 (cut list), R-06:** restore from a volume snapshot only if time allows.

Then a teammate who did not run them repeats the restore drill (Step 3) and the
crash (Step 4a) once (Task 19 Step 7), marked in INDEX.

## 9. Team members

**SSH:** each member is a file `infra/team-keys/<user>.pub`. Adding or removing
one never rebuilds a VM; running VMs are synced with
`infra/scripts/team_users.sh`, run by a member who already has access. The order
matters (`infra/team-keys/README.md`):
- **add:** PR with the new `.pub` → before merging, a member runs
  `infra/scripts/team_users.sh --dry-run ops app-staging` and then without
  `--dry-run`, **from the PR's branch** (add `db-prod app-prod` once they exist)
  → a teammate approves → merge;
- **remove:** PR deleting the file → approve, merge → right after, sync from
  `cloud-project` → re-run Delivery and Ops stack (their host audit compares
  `AllowUsers` with `infra/team-keys/`).

**Grafana:** log in once with the admin user from the Proton Drive note, then
Administration → Users → New user for each person (personal accounts, not the
admin login, for daily use). Remove: Administration → Users → delete. Grafana
locks an account for a while after repeated wrong passwords (brute-force
protection); other accounts keep working.

**ntfy:** to stop someone getting alerts, change the topic (section 11).

## 10. Runner: register again

Needed when ops was rebuilt or the runner was removed in GitHub. The runner is
installed by cloud-init in `/opt/actions-runner` (user `runner`). Use the owner
token for the one-hour registration code and the commands in `HANDOVER.md`
("Owner-only GitHub actions" and Task 16). If a stale registration exists, the
owner token can delete it: `gh api repos/Cl3mi/labyrinth/actions/runners` lists
them, `gh api -X DELETE repos/Cl3mi/labyrinth/actions/runners/<id>` removes one
(*untested*).

## 11. Rotate a secret

Environment secrets are set with the owner token (`HANDOVER.md`). After a change,
the next deploy writes the new value into the VM's `.env`. All procedures here
are *untested drafts*; D-02 tests the DB app password one on staging.

| Secret | How |
|---|---|
| `DB_MONITOR_PASSWORD` (staging, production) | `gh secret set … --env <env>`, then run Delivery: every deploy sets the role's password from the env file |
| `DB_APP_PASSWORD` | `gh secret set DB_APP_PASSWORD --env <env>` → run Delivery (game containers get the new value and cannot log in until the next step; games go on without recording) → right after, set the role password from the new env file (below) → persistence resumes |
| `DB_OWNER_PASSWORD` | as `DB_APP_PASSWORD` with `labyrinth_owner` and `DB_OWNER_PASSWORD`; the migration job of that deploy fails until the role is changed: change the role, then run Delivery again |
| `S3_ACCESS_KEY` / `S3_SECRET_KEY` | the project has one S3 key pair (CloudStack UI → Storage → Buckets → details); a new pair: update both environments' secrets, the Proton Drive env file and everyone's local env file, then redeploy |
| `NTFY_TOPIC` | new random topic (`team02-alerts-$(openssl rand -hex 16)`), `gh secret set NTFY_TOPIC --env ops`, run Ops stack, everyone subscribes to the new topic, update the Proton Drive note |
| `GRAFANA_ADMIN_PASSWORD` | Grafana applies it only when its database is first created: change it in Grafana (profile of the admin user), then also in the secret and the Proton Drive note |
| `DEPLOY_SSH_KEY` (per environment) | new pair `ssh-keygen -t ed25519 -N "" -C deploy-<env> -f team02-deploy-<env>`; the `.pub` into `infra/deploy-keys/<env>.pub` replaces the VMs of that environment (it is in the user data): plan it as a replacement (section 12); the private key into the environment secret; delete the local private file |
| CloudStack API key (personal) | Profile → Generate keys (invalidates the old pair), update your own env file and `cmk` |
| tofu state passphrase | *not a simple rotation:* the state is encrypted with it. OpenTofu supports a fallback key for migration; plan it with the whole team, never change it during an apply phase |
| age backup key pair | new pair as in HANDOVER; commit the new `age.pub`, redeploy; keep the **old** private key at least 14 days (older backups are encrypted to it) |

Set a DB role password from the env file on the DB VM (staging shown; prod:
`team02-db-prod`). The value goes from the env file into psql by environment,
never on a command line, and a failing statement is not logged:
```sh
ssh team02-app-staging "sudo -u deploy bash -c 'source /home/deploy/labyrinth/db/lib.sh && load_env DB_APP_PASSWORD && DB_APP_PASSWORD=\$DB_APP_PASSWORD docker exec -i -e DB_APP_PASSWORD labyrinth-postgres psql -X -q -v ON_ERROR_STOP=1 -U postgres -d postgres'" <<'SQL'
\getenv pw DB_APP_PASSWORD
SET log_min_error_statement = panic;
SET password_encryption = 'scram-sha-256';
ALTER ROLE labyrinth_app PASSWORD :'pw';
SQL
```
(`deploy/db/set_monitor_password.sh` does the same for the monitor role on every
deploy.)

## 12. Replace a VM

Any change to an embedded file (`infra/cloud-init/*`, the rootfs metrics files,
game ports in `deploy/envs/*.json`) or a deploy key replaces the VMs that embed
it. Team keys do not.

1. Env file loaded, `cd infra`, `tofu init`.
2. `../infra/scripts/stage1_snapshot.sh before-<label>`.
3. `tofu plan -out tfplan` (prod VMs exist: add `-var enable_prod=true`, or the
   plan destroys them; `plan_guard.sh` would refuse that anyway).
4. The plan must show a **replacement** of exactly the VM you mean. Then
   `ALLOW_DELETE='cloudstack_instance.vm["app-staging"] terraform_data.port_forward' ../infra/scripts/plan_guard.sh tfplan`
   (the new VM id replaces the port forwards too: the destroy removes the old
   ones, the create sets them for the new VM; a prod VM also needs `ALLOW_PROD_VM='cloudstack_instance.vm["app-prod"]'`;
   announce a window first).
5. Team looks at the plan; `tofu apply tfplan`.
6. `tofu plan` again: no changes, **no disk diff**.
7. `../infra/scripts/stage1_snapshot.sh after-<label>` and diff with before.
8. New VM = new host keys: delete its line in `infra/known_hosts`, run
   `infra/scripts/collect_host_keys.sh <vm>` (ops rebuilt: delete the `ops` line
   and pass `--ops-fingerprint` from the console, HANDOVER Task 16), commit in a
   PR, merge.
9. Re-run Delivery (or Ops stack for ops). The deploy recreates everything on the
   VM. Ops rebuilt: register the runner again (section 10) first.
10. Check the data volume: `ssh team02-<vm> 'findmnt /srv/data; ls -a /srv/data'`
    shows the mount and the marker `.team02-<role>`.

**The data volume did not come back:** Docker stays down on purpose (it starts
only when `/srv/data` is mounted from the volume labelled `team02-data`). Check in
the CloudStack UI (Storage → Volumes → `team02-<vm>-data`) whether it is attached
to the new VM. If not, attach it (*untested*):
`cmk attach volume id=<volume id> virtualmachineid=<new vm id>`; the retrying
`team02-data.service` mounts it within 15 s and Docker starts. Then
`tofu plan` must show no disk change; note it in CHANGELOG. A volume carrying
another VM's marker is refused; never format a data volume by hand.

## 13. Cutover

**Done 12.12.2026, 21:01 UTC: Stage 1 is parked** (evidence `2026-12-12_PK-01.txt`).
A stopped VM still counts against the 12 GB RAM and still costs money
(platform docs, "Limits je Team"), so stopping alone frees nothing. Instead:
`team02-game-01` stopped → root volume snapshot `team02-game-01-root-park-20261212`
(`3583b27e-1d68-4ba0-a49b-39ce51e5c23e`) → template `team02-game-01-park-20261212`
(`d9a38281-9bad-4e7a-b196-66af3651559d`) → VM destroyed with expunge. Network
`team02-net`, IP 172.16.20.14 and its two firewall rules stay. Freed: 4 GB RAM,
2 vCPU, one VM.

**Bring Stage 1 back** (needs 4 GB RAM and 2 vCPU free in the project; ~5 min):
```sh
set -a; . ~/.config/team02/env; set +a
P=cd9db827-32a4-4680-a337-da9002ed7888
cmk deploy virtualmachine projectid=$P name=team02-game-01 \
  zoneid=15f6f0a7-389e-4ee7-b4fd-5036429aac48 \
  templateid=d9a38281-9bad-4e7a-b196-66af3651559d \
  serviceofferingid=29eece06-ba26-465b-83c6-e023e1e1ac69 \
  networkids=deae537a-4da7-49d3-aaa3-6abf01912b96 ipaddress=10.1.0.158 \
  keypair=team02-key
VM=<id from the answer>
IP=746aa0a9-7f65-4cf2-b0f8-b64795d08fc6   # 172.16.20.14
cmk create portforwardingrule projectid=$P ipaddressid=$IP virtualmachineid=$VM protocol=tcp \
  publicport=22 publicendport=22 privateport=22 privateendport=22 openfirewall=false
cmk create portforwardingrule projectid=$P ipaddressid=$IP virtualmachineid=$VM protocol=tcp \
  publicport=8082 publicendport=8091 privateport=8082 privateendport=8091 openfirewall=false
```
The disk is the Stage 1 disk of 12.12. (systemd units, autoscaler, team users), so
the game servers start and register in the lobby by themselves. Update the `vm`
line in `tools/stage1-ids.txt` with the new ID. Never change anything else on Stage 1.

## 14. Known traps

- A delivery run queued before `infra/known_hosts` was committed fails at the
  first SSH connection; re-run it.
- A deploy whose image pull fails keeps the old `.env` but the compose files on
  the VM are already the new ones; the next good deploy fixes both.
- `deploy/db/backup/age.pub` missing: staging deploys without backup units (a
  warning in the deploy log), prod refuses to deploy.
- Setting `"live": true` in `prod.json` before prod's first deploy is through
  starts prod's probes too: expect `GameInstanceDown`/`TargetDown` for prod for a
  few minutes. If prod's deploy fails, set `live` back to `false` (PR).
- `team_users.sh` refuses when your key in the repo differs from the one you log
  in with; `--force` only when you change your own key on purpose.
- Only one person runs tofu at a time (the state is locked while a command runs).
- `RESTORE_SSH` (restore_from_laptop.sh) takes one command, not a command with
  options: put `ssh -F <config>` into a two-line wrapper script and pass its path.
- `verify-staging` plays a full game: a fingerprint taken before a pipeline run
  differs afterwards by that game. Compare only games that ended before your
  "before" time (I-03 evidence has the query).
- "Run workflow" (rollback, manual ops run) only exists for workflows on the
  default branch; it is `cloud-project` since 12.12.
- If your laptop user name differs from your team user, set
  `VM_SSH_USER=<you>` (and `VM_SSH_OPTS="-i <key>"` if the key is not your
  default) for `collect_host_keys.sh` and `team_users.sh`.
- A rebuilt VM has new host keys: run `collect_host_keys.sh <vm>` (read through
  ops) and commit `infra/known_hosts` before the next deploy; a rebuilt **ops**
  needs the console fingerprint again (`--ops-fingerprint`).
- The data disks have no `delete_protection`: the platform does not allow
  `updateVolume` for team accounts. Never delete a `*-data` volume in the UI.
- `cloudstack_port_forward`/`cloudstack_snapshot_policy` are not used (provider
  0.7.0 cannot see project resources); `infra/scripts/port_forward.sh` and
  `snapshot_policy.sh` do it through `cmk` during the apply, so tofu needs a
  working `cmk` config in your env file.
