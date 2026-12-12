# Stage 2 infrastructure (OpenTofu)

Creates the Stage 2 part of the team's CloudStack project and nothing else:

| File | What |
|---|---|
| `network.tf` | network `team02-s2` (10.1.2.0/24, gateway 10.1.2.1, offering `isolated-internet`) with its own source-NAT IP (`source_nat_ip = true`; output `public_ip`) |
| `vms.tf` | `ops` 10.1.2.10, `app-staging` 10.1.2.30, and with `enable_prod = true` also `db-prod` 10.1.2.21 and `app-prod` 10.1.2.20; cloud-init from `cloud-init/` |
| `volumes.tf` | data volumes: ops 20 GB (`d1.20`), app-staging and db-prod 10 GB (`d1.10`) |
| `snapshots.tf` | daily volume snapshots of the two database volumes, 03:30 Vienna, 7 kept (set by `scripts/snapshot_policy.sh` through `cmk`) |
| `firewall.tf`, `portforward.tf` | on the Stage 2 IP only, source `10.98.0.0/16`: 9082–9091 → app-prod, 9182 → app-staging, 22 and 3000 → ops. The firewall is `managed = true`; the forwards are set by `scripts/port_forward.sh` through `cmk` (provider 0.7.0 cannot see project VMs), which also removes forwards that are not wanted |
| `known_hosts` | SSH host keys of the VMs keyed by VM name (public; `scripts/collect_host_keys.sh` writes it) |
| `scripts/team_users.sh`, `scripts/collect_host_keys.sh` | from a team laptop: sync team users on running VMs; collect host keys |
| `backend.tf` | state in S3 `team02-tfstate/stufe2/terraform.tfstate` (lock file), encrypted by OpenTofu (state and plan) |

Stage 1 (its VM, network, IP and rules) is not referenced anywhere. The
identifiers that must never appear are listed in `../tools/stage1-ids.txt`;
`tests/check.sh unit` fails if any of them shows up under `infra/` or `deploy/`.

## Safety rails

- `prevent_destroy` on the network and the data volumes.
- Instances: `expunge = true`; a replacement destroys the old VM before creating
  the new one (the RAM limit leaves no room for both).
- **User data is immutable.** `terraform_data.user_data[<vm>]` holds the hash of
  each VM's rendered cloud-init and replaces the VM when it changes; the instance
  ignores in-place changes of `user_data` (they would stop and start the VM). A
  changed template or deploy key therefore shows up as a replacement in the plan.
  **Team keys are the exception:** the hash is taken over the user data rendered
  without team users (`module.cloud_init_hash`), so adding or removing a file in
  `team-keys/` never replaces a VM. The instances still get the user data with
  every current key, so a new or rebuilt VM has the whole team;
  running VMs are synced with `scripts/team_users.sh` (`team-keys/README.md`).
  The output `user_data_hash` shows each VM's hash.
  **The hash includes every file embedded in the user data**:
  `cloud-init/*` (templates, `setup.sh`, `prepare-data.sh`, `install-units.sh`,
  `host-facts.sh`, `install-runner.sh`), `deploy/agents/rootfs_metrics.sh` with its
  `labyrinth-rootfs-metrics.service`/`.timer`, and the game ports and exporter
  flags in `deploy/envs/*.json`. Editing one of them replaces every VM that
  embeds it, db-prod and app-prod included; `plan_guard.sh` stops the prod part
  unless `ALLOW_PROD_VM` (and `ALLOW_DELETE`) name the VM. Plan such a change for
  a maintenance window, or keep the change out of the embedded files.
- The instances get the cloud-config gzipped and base64-encoded (CloudStack
  takes at most 32 KB of base64 user data; the plain ops cloud-config is about
  25 KB); cloud-init unpacks it.
- **Deploy units through one root command.** `deploy` has no general sudo. It
  may run exactly `sudo /usr/local/sbin/team02-install-units` and
  `sudo /usr/local/sbin/team02-host-facts`, both without arguments
  (`/etc/sudoers.d/team02-deploy`, checked with `visudo -c` at first boot). The
  installer (root-owned, 0755) has deploy itself pack `/opt/labyrinth/units/`
  (owned by deploy) and unpacks it into a private directory without following
  links (root never opens a path in deploy's directory), refuses the whole run on any
  symlink, non-regular file or name other than `labyrinth-<name>.service|timer`,
  installs the units root-owned into `/etc/systemd/system`, reloads systemd and
  enables and starts every installed timer. The deploy copies the backup, prune
  and autoscaler units there and calls it. (deploy is in the docker group, which
  is root-equivalent anyway; the narrow rule keeps the sudo surface to two
  reviewed scripts.) `team02-host-facts` is read-only: it prints the effective
  SSH configuration (`sshd -T`) and the ufw state and rules, which the
  deploy's host audit (`tests/security/host_audit.sh`) compares with the
  expected values.
- **Fail-closed data volume.** On VMs with a data volume Docker starts only once
  `/srv/data` is mounted from the volume with the label `team02-data`
  (`cloud-init/prepare-data.sh`, run and retried every 15 s by
  `team02-data.service`; `docker.service` has `RequiresMountsFor=/srv/data` and
  `ConditionPathIsMountPoint=/srv/data`). A disk is formatted only if it is the
  single fixed, writable, unpartitioned disk ≥ 1 GiB besides the root disk on
  which `blkid -p` exits exactly 2 (probed, nothing found), and right before
  `mkfs` a second look finds no `team02-data` filesystem, `wipefs -n` prints
  nothing and the first MiB reads back as zeros; anything else refuses (exit 1).
  A volume with another VM's marker is refused. After a VM replacement the volume is attached after the new VM has
  booted; the retrying service picks it up and starts Docker.
- **`scripts/plan_guard.sh`** refuses a plan that deletes or replaces anything
  not named in `ALLOW_DELETE`, deletes a network or volume at all, updates or
  replaces a prod VM without `ALLOW_PROD_VM` (any `cloudstack_instance` with the
  index `app-prod`/`db-prod`, also inside a module, or planned with the name
  `team02-app-prod`/`team02-db-prod`), has a change without an action or with an
  unknown one, contains an unexpected resource type, or contains a Stage 1
  identifier.
- **`scripts/stage1_snapshot.sh <label>`** writes a read-only snapshot of Stage 1
  (VM, firewall rules, port forwards) to the evidence folder; the snapshots before
  and after an apply must be identical.

## Apply (from a laptop on the VPN, or the pipeline)

Credentials only in the environment: `CLOUDSTACK_API_URL`, `CLOUDSTACK_API_KEY`,
`CLOUDSTACK_SECRET_KEY`, `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY` (S3 state)
and `TF_VAR_state_passphrase` (state encryption, at least 16 characters).

```bash
tests/check.sh boot          # recommended when cloud-init or an embedded file changed (QEMU, ~20 min)
cd infra
tofu init
../infra/scripts/stage1_snapshot.sh before-p1        # label per apply: p1 first apply, p2 prod, ...
tofu plan -var enable_prod=false -out p1             # -var enable_prod=true once prod exists or for apply #2
../infra/scripts/plan_guard.sh p1                    # exit 0 required
tofu apply p1
tofu plan -var enable_prod=false                     # "No changes."
../infra/scripts/stage1_snapshot.sh after-p1
diff ../cloud-project/stufe2/evidence/$(date -u +%F)_I-05-before-p1.json \
     ../cloud-project/stufe2/evidence/$(date -u +%F)_I-05-after-p1.json
tofu output public_ip                                # -> deploy/envs/{staging,prod}.json public_ip
```

The snapshot files are named by the UTC date; if the date changed between before
and after, diff the two files by name. `HANDOVER.md` (in `cloud-project/stufe2/`)
has the full first-apply sequence, including the host keys and the runner.

A deliberate VM replacement names the resource, e.g.
`ALLOW_DELETE='cloudstack_instance.vm["app-staging"] terraform_data.port_forward' plan_guard.sh tfplan` (the port forwards follow the new VM id); for a
prod VM also `ALLOW_PROD_VM='cloudstack_instance.vm["app-prod"]'`.

After an apply that created or rebuilt a VM, collect its SSH host keys into
`known_hosts` and commit the file (the deploy and `team_users.sh` check every
connection against it; the GitHub environment variable `SSH_KNOWN_HOSTS`
overrides it only when set):

```bash
infra/scripts/collect_host_keys.sh --ops-fingerprint SHA256:...   # all four VMs
git add infra/known_hosts && git commit -m "Host keys after apply"
```

Trust starts at ops. While `known_hosts` has no `ops` line (first apply, or ops
was rebuilt: delete its line first), the script reads ops's key with
`ssh-keyscan` and accepts it only if its fingerprint equals the one on the ops
console: open the VM console in the CloudStack UI (Compute → Instances →
`team02-ops` → View console) and read the ED25519 line above the login prompt,
`256 SHA256:… root@team02-ops (ED25519)` (`setup.sh` writes the fingerprints to
`/etc/issue.d/team02-hostkey.issue` at first boot; press Enter if the prompt was
drawn before that). Pass the `SHA256:…` value as `--ops-fingerprint` or confirm
when asked. The other VMs' keys are then read with `ssh-keyscan` from ops over the
internal network, through the checked connection. A VM that does not answer
(not created yet) keeps its old line.

After the first apply of ops, register the runner by hand. cloud-init installs it
(checksum-verified) in `/opt/actions-runner`, owned by the user `runner`, but
registration needs a one-time code from GitHub, valid for one hour. Only the
repository owner can create that code; teammates do it with the fine-grained
token from the team's shared drive (`cloud-project/stufe2/HANDOVER.md` shows how
without leaving it in the shell history). On ops, as your team user:

```bash
ssh <you>@<s2-ip>
read -rs RUNNER_TOKEN                     # paste the registration code, Enter
sudo -u runner bash -c 'cd /opt/actions-runner && ./config.sh --unattended \
  --url https://github.com/Cl3mi/labyrinth --token "$0" --labels team02,ops --name team02-ops' "$RUNNER_TOKEN"
unset RUNNER_TOKEN
sudo bash -c 'cd /opt/actions-runner && ./svc.sh install runner && ./svc.sh start'
```

`config.sh` refuses to run as root and works on its own directory, so it runs as
`runner` from there; `svc.sh` needs root and the runner directory as its working
directory, and installs a systemd service that runs as `runner` (`config.sh`
writes `svc.sh` into the directory when it registers). The runner then shows
"Idle" under Settings → Actions → Runners. (`tests/check.sh boot` checks that
`config.sh` starts as `runner` and the `svc.sh` template is there on the ops
profile.)

## SSH from your laptop

`~/.ssh/config` for the VMs (VPN on; `<s2-ip>` from `deploy/envs/staging.json`,
`<repo>` the absolute path of your checkout). Host keys are checked against the
committed `known_hosts`, keyed by VM name:

```
Host team02-ops
  HostName <s2-ip>
  User <you>
  HostKeyAlias ops
  UserKnownHostsFile <repo>/infra/known_hosts
  StrictHostKeyChecking yes

Host team02-app-staging team02-app-prod team02-db-prod
  User <you>
  ProxyJump team02-ops
  UserKnownHostsFile <repo>/infra/known_hosts
  StrictHostKeyChecking yes

Host team02-app-staging
  HostName 10.1.2.30
  HostKeyAlias app-staging
Host team02-app-prod
  HostName 10.1.2.20
  HostKeyAlias app-prod
Host team02-db-prod
  HostName 10.1.2.21
  HostKeyAlias db-prod
```

`ProxyJump team02-ops` goes through ops with that entry's own settings (its host
key alias `ops`). Then `ssh team02-app-staging` works. The scripts
(`team_users.sh`, `collect_host_keys.sh`) don't need this; they build the same
path themselves.

## What cloud-init sets up (`cloud-init/`)

`main.tf` is a module that renders one VM's cloud-config from `app.yaml.tftpl`,
`db.yaml.tftpl` or `ops.yaml.tftpl`; the boot tests render it the same way.

- Users: team users from `team-keys/` (sudo, key only; on running VMs kept in
  sync by `scripts/team_users.sh`), `deploy` (the
  environment's key from `deploy-keys/`, restricted to ops; group `docker`, no
  sudo), on ops `runner` (no Docker group, no sudo, no key). No password for
  anyone, no default `ubuntu` user.
- SSH: `sshd_config.d/10-team02.conf`: public keys only, no root login,
  `AllowUsers` = team users + deploy (+ runner on ops). The host key
  fingerprints are shown on the console login screen
  (`/etc/issue.d/team02-hostkey.issue`).
- Docker CE 29.x (apt pin) with the compose plugin; `daemon.json`: json-file logs
  10 MB × 3 with `tag={{.Name}}` (Alloy labels log lines with it) and
  `live-restore`.
- ufw, default deny inbound (`setup.sh`, rules in `/etc/team02/ufw.rules`):

  | VM | Allowed inbound (tcp) |
  |---|---|
  | all | 22 from 10.1.2.10 (ops) |
  | ops | 22, 3000 from 10.98.0.0/16; 3100 from 10.1.2.0/24; 9100, 8080, 3100, 12345 from the ops bridge 172.30.84.0/24 |
  | app-prod | 9082–9091 from 10.98.0.0/16 and from 10.1.2.10 (probes); 9100, 8080, 8899, 12345 from 10.1.2.10 |
  | app-staging | 9182 from 10.98.0.0/16 and from 10.1.2.10; 9100, 8899 from 10.1.2.10 |
  | db-prod | 5432 from 10.1.2.20; 9100, 9187, 12345 from 10.1.2.10 |

  The game ports and the exporter ports follow `deploy/envs/<env>.json`
  (`base_port`, `instance_count`, `cadvisor`, `alloy`).
- 1 GB swap on ops, db-prod and app-staging (never on app-prod), unattended
  security upgrades, `age`, Python 3.
- The root-disk metrics timer (`deploy/agents/labyrinth-rootfs-metrics.*`) and
  the textfile directory `/var/lib/node_exporter/textfile` (owned by deploy).
- Directories: `/etc/labyrinth` and `/opt/labyrinth/autoscaler` on the app VMs
  (filled by the deploy), `/home/deploy/labyrinth`, `/opt/labyrinth/units`; on the data volume the
  directories the stacks bind-mount (`postgres`; on ops `prometheus`,
  `prometheus-targets`, `alertmanager`, `alertmanager-secret`, `loki`,
  `grafana`) with the owners the containers run as.
- On ops the GitHub Actions runner 2.338.2 in `/opt/actions-runner`
  (checksum-verified, not registered).

Nothing secret is in the user data; `tests/plan.tftest.hcl` fails if it matches
`password|secret|token|BEGIN .*PRIVATE KEY` (the directory name
`alertmanager-secret` excepted).

## Tests

- `tests/check.sh unit`: `tofu fmt -check`, `tofu init -backend=false`,
  `tofu validate`, `tofu test` (`tests/plan.tftest.hcl`, mock provider, no cloud
  contact), the plan guard against `scripts/fixtures/*.json`
  (`scripts/test_plan_guard.sh`), `prepare-data.sh` against stubbed disk tools
  (`cloud-init/test_prepare_data.sh`), the snapshot normalisation
  (`scripts/test_stage1_snapshot.sh`) and the Stage 1 identifier check.
- `tests/check.sh unit` also runs `scripts/test_team_users.sh`:
  `team_users.sh` and `collect_host_keys.sh` against stubbed `ssh` and
  `ssh-keyscan` (refusals, connection paths, host key options).
- `tests/check.sh boot`: boots each profile in QEMU and checks it
  (`tests/boot/`), including the boot without data volume (F-10), the staging
  profile in 1 GB with a game (B-04), and `team_users.sh` / `collect_host_keys.sh`
  against a running VM (B-05: a user added, removed, added again). Run it before
  an apply that changes cloud-init or a file embedded in the user data
  (recommended, not required when only docs or team keys changed since the last
  green run).

Versions: OpenTofu ≥ 1.10 (tests use 1.13.10), provider `cloudstack/cloudstack`
0.7.0 (lock file committed, with the `zh:` hashes of every platform the
provider release ships, so `tofu init` verifies the download on any team laptop
and on the runner).
