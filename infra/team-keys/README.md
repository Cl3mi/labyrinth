# Team keys

One SSH public key per team member, named `<user>.pub` (lower-case user name,
not `root`, `deploy`, `runner` or `ubuntu`). Each file becomes a user with sudo
(no password, key-only login) on every Stage 2 VM, and the user is added to
`AllowUsers`.

Only public keys go here. The plan fails while this directory has no key, because
nobody could log in to the VMs. Adding or removing a key changes every VM's user
data and therefore replaces the VMs (see `../README.md`); plan such a change for a
maintenance window.
