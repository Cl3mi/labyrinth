### Task 12: Infrastructure as code (D1, D4, D6, D9)

**Files:** Create:
- `infra/{versions,backend,providers,variables,locals,network,volumes,vms,snapshots,firewall,portforward,outputs}.tf`
- `infra/cloud-init/{app,db,ops}.yaml.tftpl`, `infra/cloud-init/prepare-data.sh`
- `infra/team-keys/*.pub`, `infra/deploy-keys/*.pub`
- `infra/tests/plan.tftest.hcl`
- `infra/scripts/{plan_guard.sh,stage1_snapshot.sh}`
- `infra/scripts/fixtures/{plan_ok,plan_deletes_network,plan_touches_stage1_id,plan_updates_prod_vm,plan_unknown_type}.json`
- `tests/boot/{boot_local.sh,assert_host.sh}`
- `infra/README.md`

**Interfaces:**
- **Backend `s3`:**
  - bucket `team02-tfstate`, key `stufe2/terraform.tfstate`;
  - `use_lockfile = true`, `use_path_style = true`,
    `endpoints = { s3 = "https://s3.cloud.dibse.at" }`, `region = "us-east-1"`;
  - `skip_credentials_validation`, `skip_requesting_account_id` and
    `skip_metadata_api_check` = true;
  - `encryption`: `pbkdf2` key provider from `var.state_passphrase`, method
    `aes_gcm`, `enforced = true` for state and plan.
- **`network.tf`:** `cloudstack_network.s2` (Platform values),
  `prevent_destroy = true`. The source-NAT IP comes via `source_nat_ip = true` /
  `source_nat_ip_id`. Check the pinned provider's `r/network` docs first; fallback
  is `cloudstack_ipaddress` with `network_id` (IP 3 of 3, note in CHANGELOG).
  Output `public_ip`.
- **`vms.tf`:** `for_each` over `{ops, app-staging, db-prod, app-prod}`;
  `var.enable_prod` (default `false`) gates db-prod and app-prod; fixed
  `ip_address`; `expunge = true`; `user_data` = rendered template;
  `terraform_data.user_data[each.key]` holds `sha256(rendered)`;
  `lifecycle { replace_triggered_by = [terraform_data.user_data[each.key]] }`.
- **`volumes.tf`:** `cloudstack_disk` (`attach = true`, `d1.10`/`d1.20`),
  `prevent_destroy = true`.
- **`snapshots.tf`:** `cloudstack_snapshot_policy` for the db-prod and app-staging
  data disks: `DAILY`, schedule `30:03`, `timezone = "Europe/Vienna"`,
  `max_snaps = 7`.
- **`firewall.tf`, `portforward.tf`:** only on the s2 IP, `managed = true`, ports
  per Global Constraints, `cidr_list = ["10.98.0.0/16"]`; the prod range is one
  forward with `public_end_port`/`private_end_port`.
- **cloud-init:**
  - users: team users from `infra/team-keys/*.pub` (sudo, key only); `deploy`
    (environment's key from `infra/deploy-keys/`, with the `from=` options, group
    `docker`); `runner` on ops (no docker group, no sudo);
  - SSH: `ssh_pwauth: false`, sshd drop-in;
  - Docker CE pinned major; `/etc/docker/daemon.json` with log-opts incl.
    `tag={{.Name}}` and `live-restore: true`;
  - `age`; ufw per DESIGN §5.3; 1 GB swap on db, staging and ops;
    unattended-upgrades;
  - the runner binary on ops is checksum-verified, not registered;
  - no secrets.
- **`prepare-data.sh`:**
  - **existing filesystem** with label `team02-data`: mount it at `/srv/data`;
  - **no filesystem:** `mkfs.ext4 -L team02-data`, mount, write the marker
    `/srv/data/.team02-<role>`;
  - **no disk:** exit 1.

  Plus a systemd drop-in `RequiresMountsFor=/srv/data` for `docker.service` on the
  db, staging and ops roles.
- **`plan.tftest.hcl`** (`mock_provider "cloudstack"`):
  - with `enable_prod=false`, exactly 2 instances are planned;
  - every firewall `cidr_list == ["10.98.0.0/16"]`;
  - port forwards cover exactly the Global Constraints ports;
  - no `user_data` matches `password|secret|token|BEGIN .*PRIVATE KEY`.
- **`plan_guard.sh <planfile>`** (via `tofu show -json`) exits 1 on:
  - any delete or replace without `ALLOW_DELETE=<address>`;
  - any delete or replace of `cloudstack_network`/`cloudstack_disk` at all;
  - any update or replace of `cloudstack_instance.vm["app-prod"|"db-prod"]`
    without `ALLOW_PROD_VM=<address>`;
  - any resource type outside `{cloudstack_network, cloudstack_ipaddress,
    cloudstack_instance, cloudstack_disk, cloudstack_firewall,
    cloudstack_port_forward, cloudstack_snapshot_policy, terraform_data}`;
  - any Stage 1 ID anywhere in the plan JSON.
- **`stage1_snapshot.sh <label>`** (read-only `cmk`): Stage 1 VM (id, state,
  offering, NIC IP), firewall rules and port forwards on `746aa0a9…`, normalized and
  sorted → `evidence/<date>_I-05-<label>.json`.
- **`boot_local.sh <role> [--no-data-disk] [--memory MB]`:** renders the template
  with test keys and boots it in QEMU from the Ubuntu 24.04 cloud image with a
  blank second disk.
- **`assert_host.sh <role>`** over SSH checks: users, effective sshd config, ufw
  rules vs DESIGN §5.3, docker running, `/srv/data` mounted with marker, swap, no
  password set, unattended-upgrades enabled.

- [ ] **Step 1:** Read the pinned provider's `r/network` docs (source-NAT IP attribute). Then `tofu fmt -check && tofu init -backend=false && tofu validate && tofu test` → PASS.
- [ ] **Step 2:** `plan_guard.sh` against the five fixtures → 0, 1, 1, 1, 1.
- [ ] **Step 3:** `boot_local.sh app`, `db`, `ops` → all assertions PASS. Evidence `B-01..03`.
- [ ] **Step 4: B-04.** `boot_local.sh app-staging --memory 1024`: load the staging images (`docker save | ssh … docker load`), start the staging stacks with the fake lobby, play one `protocol_smoke` game. Pass: `free -m` available ≥ 100 MB and no OOM in `dmesg`.
- [ ] **Step 5: F-10.** `boot_local.sh db --no-data-disk` → `docker.service` inactive, no Postgres. With the disk → started. Evidence `F-10`.
- [ ] **Step 5b: Levels.** Add `tofu fmt -check`, `tofu validate`, `tofu test` and the guard fixtures to `tests/levels/unit.sh`; create `tests/levels/boot.sh` with B-01 … B-04. `tests/check.sh unit` and `tests/check.sh boot` → PASS.
- [ ] **Step 6: Commit** `"IaC: own network, VMs with immutable user data, fail-closed data volumes, plan guard"`

---

## Controller notes for this dispatch (override the text above where they conflict)

- **No cloud contact, at all.** No CloudStack API calls (no `cmk`, no provider against the real endpoint), no SSH to cloud hosts, no `tofu init` with the real backend, no `tofu plan/apply` against the cloud, no S3 calls to `s3.cloud.dibse.at`. Allowed: `tofu fmt`, `tofu init -backend=false`, `tofu validate`, `tofu test` with `mock_provider`, and reading provider docs/source (web or the downloaded provider). `stage1_snapshot.sh` is written and shellchecked, and its normalisation is tested on a hand-made fixture JSON, but it is **never run** (a later task runs it). Never commit a `.terraform/` dir, state, plan files or `.terraform.lock.hcl` with secrets (the lock file itself is fine and should be committed).
- **Tools:** the laptop has no `tofu`, `qemu-system-x86_64` or `cloud-localds`, and you have no sudo. Use pinned container images (e.g. `ghcr.io/opentofu/opentofu:<exact version>`; for QEMU a small pinned Debian/Ubuntu image with `qemu-system-x86 qemu-utils cloud-image-utils openssh-client`, run with `--device /dev/kvm`; `/dev/kvm` is world-rw on this laptop). Add these to `tests/lib/tools.sh` the same native-first way as existing tools (native if present, else the container). Note in the report that `sudo pacman -S opentofu qemu-base cloud-image-utils` would make them native.
- **Laptop resources:** 6 CPUs, ~10 GB available RAM. Boot VMs one at a time (B-04 1024 MB; others ≤ 2048 MB), and always shut them down and remove temp disks (trap cleanup). Cache the Ubuntu 24.04 cloud image under `tests/out/cache/` or `~/.cache/labyrinth/` (gitignored), with a pinned checksum.
- **Host firewall (ufw) rules: DESIGN §5.3 plus what Tasks 8–10 found.** `assert_host.sh` checks the full list:
  - all VMs: 22 from 10.1.2.10;
  - ops: 22 and 3000 from 10.98.0.0/16; 3100 (Loki) from 10.1.2.0/24; plus from its own ops Docker bridge `172.30.84.0/24` → 9100 (node-exporter), 8080 (cAdvisor) and 3100, so Prometheus/Alloy in containers can reach host-network services. No rule for `172.30.83.0/24` (that network is gone);
  - app-prod: 9082–9091 from 10.98.0.0/16; from 10.1.2.10 → 9100, 8080, 8899 (Traefik metrics), **12345 (Alloy, host network on the VM IP)**;
  - app-staging: 9182 from 10.98.0.0/16; from 10.1.2.10 → 9100, 8080, 8899;
  - db-prod: 5432 from 10.1.2.20; from 10.1.2.10 → 9100, 8080, 9187 (postgres-exporter);
  - assert that 12345 is closed on ops and db-prod.
  Read the deploy/ compose files to confirm each port. If anything differs from this list, follow the code and say so in the report.
- **cloud-init must also provide:**
  - the root-disk textfile timer from Task 8 (`deploy/agents/rootfs_metrics.sh` + systemd timer, writing `node_rootfs_size_bytes`/`node_rootfs_avail_bytes` where node-exporter's textfile collector reads them);
  - `/srv/data` dirs the stacks expect, e.g. `/srv/data/alertmanager-secret` on ops (mode 0700). Check the compose files for every `/srv/data/...` bind mount per role;
  - the autoscaler paths from Task 5 (`/etc/labyrinth/`, `/opt/labyrinth/autoscaler/`). Create the dirs only; deploy fills them in Task 13;
  - Docker `daemon.json` log-opts with `tag={{.Name}}`, because Alloy's log parsing relies on it (check `deploy/agents/alloy/config.alloy`).
- **Public repo hygiene:** committed files never cite DESIGN.md, PLAN.md or REVIEW*.md, or decision IDs like D1, R-B4 or M1; write the reason itself. No secrets: test SSH keys are generated at test time into `tests/out/`, never committed. `infra/team-keys/` and `infra/deploy-keys/` hold only the real public keys if they already exist in the repo, otherwise a README explaining what goes there; `tofu test` uses fixture keys under `infra/tests/`.
- Stage 1 (`team02-game-01`, IP 172.16.20.14, firewall `746aa0a9…`) must never appear in a resource; the plan guard and `plan.tftest.hcl` enforce it.
- The unit level must stay fast; `boot` is its own level. `tests/check.sh unit` and `tests/check.sh boot` → PASS before the commit.
- Global Constraints changes go into your report; the controller updates the plan.
