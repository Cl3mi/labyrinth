# Team keys

One SSH public key per team member, named `<user>.pub` (lower-case user name,
not `root`, `deploy`, `runner` or `ubuntu`; exactly one key line, no options).
Each file becomes a user with sudo (no password, key-only login) on every Stage 2
VM, and the user is added to `AllowUsers`.

Only public keys go here. The plan fails while this directory has no key, because
nobody could log in to the VMs.

## Adding or removing a team member

A key change never replaces a VM: the VMs' replacement hash leaves the team users
out (see `../README.md`). New or rebuilt VMs get every key in this directory
from their user data. Running VMs are brought up to date by hand with
`../scripts/team_users.sh`.

The order matters, because a VM must never lag behind in the unsafe direction:

- **Adding someone:** open the pull request with `<user>.pub`, and before merging,
  an existing member runs the sync **from the pull request's branch**
  (`git switch <branch>`). The deploy's host audit expects `AllowUsers` to match
  this directory, so merging first would make the next deploy fail on every VM
  that does not have the new user yet; merge right after the sync (a deploy of
  the old `cloud-project` in between would find the extra user).
- **Removing someone:** merge the pull request that deletes the file, then run the
  sync **right after the merge** from `cloud-project`, then re-run the delivery
  (and the ops workflow) so the deploys check the hosts again. Until the sync, the
  removed key still works on the running VMs.

The sync, on a laptop on the VPN:

```bash
infra/scripts/team_users.sh --dry-run ops app-staging db-prod app-prod   # what would change
infra/scripts/team_users.sh ops app-staging db-prod app-prod
```

The script warns when your checkout is behind `origin/cloud-project` (`git fetch`
first): an old checkout would undo newer key changes.

Set `VM_SSH_USER=<your user>` if your laptop's `$USER` differs from your file
name here. The script connects once per VM as you (ops directly on the Stage 2
IP, the others through ops), checks every host key against
`../known_hosts`, and with sudo:
- creates each user as cloud-init does (group `sudo`, `/bin/bash`, password
  locked, sudo rule `ALL=(ALL) NOPASSWD:ALL`, `~/.ssh` 0700,
  `authorized_keys` 0600 with exactly the key from here), or rewrites an
  existing user's `authorized_keys`;
- sets `AllowUsers` in `/etc/ssh/sshd_config.d/10-team02.conf` to the team
  users + `deploy` (+ `runner` on ops), checks it with `sshd -t` and reloads
  ssh;
- for a user whose file is gone: removes it from `AllowUsers` and group
  `sudo`, empties its `authorized_keys`, locks and expires the account and
  removes its sudo rule. The home directory stays. Sessions that are already
  open keep running until they end (`sudo pkill -u <user>` ends them).

It refuses when this directory has no key (the last team user) or none for
you (you would lock yourself out).

It also refuses, on each VM, when your own key in this directory differs from the
one you log in with there (a wrong file would lock you out); `--force` changes it
anyway, e.g. when you replace your own key on purpose (keep the old key at hand
until the sync is done).

The deploy's host audit (`tests/security/host_audit.sh`) expects `AllowUsers` to
be exactly the users in this directory + deploy (+ runner), so a deploy fails on
a VM that was not synced.
