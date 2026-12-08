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
from their user data. Running VMs are brought up to date by hand:

1. Add or delete `<user>.pub` here, open a pull request and merge it into
   `cloud-project`.
2. Any existing team member, from a laptop on the VPN, on the merged commit:

   ```bash
   infra/scripts/team_users.sh --dry-run ops app-staging db-prod app-prod   # what would change
   infra/scripts/team_users.sh ops app-staging db-prod app-prod
   ```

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

Until step 2 has run, a removed key still works on the running VMs, so run it
right after the merge. The deploy's host audit (`tests/security/host_audit.sh`)
expects `AllowUsers` to be exactly the users in this directory + deploy
(+ runner), so a deploy fails on a VM that was not synced.
