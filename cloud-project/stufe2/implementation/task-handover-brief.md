# Handover task: let the team work without the repo owner

Context: PR #76 (`stufe2` → `cloud-project`) holds Stage 2. Nothing is applied in
the cloud yet (first plan reviewed: 10 creates). The repo is a personal repo: only
the owner can set environment secrets/variables, create runner registration tokens
or change package visibility. Teammates (write access) must be able to continue
Tasks 16–22 alone. Implement these three controller rulings (see the end of
`.superpowers/sdd/PLAN/progress.md`, R37–R39):

## 1. Team keys without VM replacement (R37)
- `infra/vms.tf`: `terraform_data.user_data` must hash the user data rendered
  WITHOUT team keys (e.g. a second `module "cloud_init_hash"` with `team_keys = {}`,
  or a module output that excludes the team-user parts), so adding/removing a file in
  `infra/team-keys/` never plans a replacement. The instance's `user_data` keeps all
  current keys (new or rebuilt VMs get everyone). Keep every other user-data change
  triggering replacement. Extend `infra/tests/plan.tftest.hcl`: changing only the
  team keys leaves the hash unchanged; changing anything else changes it.
- `infra/scripts/team_users.sh [--dry-run] <vm>...` (vm names: ops, app-staging,
  app-prod, db-prod): run from a laptop by any existing team user. Connects
  `ssh -J <user>@<s2-ip> <user>@<vm ip>` (ops is the bastion on <s2-ip>:22; read the
  IPs from `infra/locals.tf`/envs, public IP from `deploy/envs/staging.json`
  `public_ip`), and over one connection per VM, with sudo:
  - for each `infra/team-keys/<user>.pub`: create the user exactly like cloud-init
    does (same groups, shell, sudo rule, locked password, authorized_keys content and
    modes) or update its authorized_keys;
  - rewrite the AllowUsers line in the same sshd drop-in cloud-init writes, to team
    users + deploy (+ runner on ops), validate with `sshd -t`, then reload ssh;
  - users that have no key file any more: remove from AllowUsers, lock the account,
    empty authorized_keys (don't delete homes).
  - It must refuse to remove the last team user and the invoking user.
  Mirror cloud-init's exact choices by reading `infra/cloud-init/`. The host audit
  (`tests/security/host_audit.sh`) and `tests/boot/assert_host.sh` already expect
  AllowUsers = infra/team-keys users; keep that consistent.
  Test: in the boot level, boot one role (app is fine) with the test key, then add a
  second test user via the script (pointing it at the boot VM's SSH port; add a test
  hook for host/port/jump instead of hard-coding), assert the new user can log in and
  sudo, AllowUsers matches, then remove the user and assert login fails. shellcheck.
- `infra/team-keys/README.md` and `infra/README.md`: new procedure.

## 2. Host keys in the repo (R38)
- `infra/known_hosts` (format the deploy expects: `<vm name> <type> <key>`), empty
  with a header comment until the VMs exist. `deploy/scripts/with_deploy_key.sh` /
  `ssh_lib.sh`: use `$SSH_KNOWN_HOSTS` if set and non-empty, else the file; refuse if
  both are empty. Workflows: keep passing the variable (may be empty).
- `infra/scripts/collect_host_keys.sh` (run by a team user after an apply or rebuild):
  read each VM's host keys over the bastion (`ssh-keyscan` from ops, or reading
  `/etc/ssh/ssh_host_*_key.pub` over the verified team-user connection; the first
  connection to ops must be checked against the console/cloud-init output, document
  how) and rewrite `infra/known_hosts`. Tests for the file/variable selection
  (test_deploy.sh style).

## 3. Authenticated image pull (R39)
- delivery.yml deploy jobs: `permissions: packages: read` (plus what they have);
  pass `GHCR_TOKEN: ${{ secrets.GITHUB_TOKEN }}` and `GHCR_USER: ${{ github.actor }}`.
- deploy.sh / host_steps.sh: before the pull in `activate`, if GHCR_TOKEN is set,
  `docker login ghcr.io -u "$GHCR_USER" --password-stdin` on the VM (token via stdin
  over SSH, never in argv, env files or logs), pull, then `docker logout ghcr.io`
  always (also on failure). Without the token, behave as now (public image). Stub
  tests in test_host_steps.sh / test_deploy.sh: login before pull, logout on success
  and failure, token never in argv or the calls log.
- deploy/README.md: the package may stay private.

## Rules
Same guardrails as always (global-constraints.md): no cloud contact (no CloudStack,
no SSH to cloud hosts, no tofu against the real backend: tofu test/validate only),
no secrets in git, no game code changes, stage files explicitly, never push. The
planning docs are committed now (update PLAN.md/DESIGN.md text where these rulings
change what they say, e.g. DESIGN §5 users/AllowUsers, M4/M7, Task 16 known hosts).
`tests/check.sh unit` and `tests/check.sh boot` → PASS. CHANGELOG entry. Commit
locally with the trailer `Co-Authored-By: Claude Opus 5.5 <noreply@anthropic.com>`.
Report to `.superpowers/sdd/PLAN/task-handover-report.md`; reply ≤ 10 lines.
