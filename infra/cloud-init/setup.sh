#!/usr/bin/env bash
# team02-setup: first-boot host setup of a Stage 2 VM. cloud-init runs it once
# (runcmd), after users, files and packages are in place. Everything it needs is
# in /etc/team02/ (written by cloud-init, see infra/cloud-init/main.tf):
#   name        the VM name (ops, app-staging, db-prod, app-prod)
#   ufw.rules   "<port> <source> <reason>" per line: the only inbound traffic
#   host-dirs   "<path> <owner> <mode>" per line: directories on the root disk
# VMs with a data volume also have team02-data.service: Docker starts only after
# it has mounted the volume. The others start Docker here.
set -euo pipefail

log() { echo "team02-setup: $*"; }

# 1. host firewall: default deny inbound, enabled before the rules are added, so a
#    failing rule leaves the VM closed rather than open
ufw default deny incoming
ufw default allow outgoing
ufw --force enable
while read -r port from why; do
  case $port in '' | '#'*) continue ;; esac
  ufw allow proto tcp from "$from" to any port "$port" comment "$why" >/dev/null
  log "ufw: allow tcp $port from $from ($why)"
done </etc/team02/ufw.rules

# 2. sudoers drop-in of deploy: removed again if visudo does not accept it (a
#    broken drop-in would disable sudo for everyone)
if ! visudo -cqf /etc/sudoers.d/team02-deploy; then
  rm -f /etc/sudoers.d/team02-deploy
  log "sudoers drop-in for deploy rejected by visudo, removed"
  exit 1
fi

# 3. directories on the root disk
while read -r path owner mode; do
  case $path in '' | '#'*) continue ;; esac
  install -d -o "${owner%%:*}" -g "${owner##*:}" -m "$mode" "$path"
done </etc/team02/host-dirs
# write_files created the parent directories of deploy's files as root
chown -R deploy:deploy /home/deploy/labyrinth

# 4. SSH policy from sshd_config.d (checked before the restart). Ubuntu 24.04
#    starts sshd by socket activation, so /run/sshd exists only after a first
#    connection, and `sshd -t` fails without it.
install -d -m 0755 /run/sshd
sshd -t
systemctl restart ssh.service

# 5. SSH host key fingerprints on the console login screen (tty1, which the
#    CloudStack UI's console shows; cloud-init prints them only to the serial
#    console). Lines as `ssh-keygen -l` prints them, so the ED25519 line is
#    compared as is with what infra/scripts/collect_host_keys.sh shows.
mkdir -p /etc/issue.d
{
  echo "SSH host key fingerprints of team02-$(cat /etc/team02/name):"
  for t in ed25519 ecdsa rsa; do
    f=/etc/ssh/ssh_host_${t}_key.pub
    [ ! -f "$f" ] || ssh-keygen -l -f "$f"
  done
  echo
} >/etc/issue.d/team02-hostkey.issue
chmod 0644 /etc/issue.d/team02-hostkey.issue
# a getty already waiting re-reads the issue files
agetty --reload 2>/dev/null || true
log "host key fingerprints in /etc/issue.d/team02-hostkey.issue"

# 6. timers and services
systemctl daemon-reload
systemctl enable --now labyrinth-rootfs-metrics.timer
if [ -f /etc/systemd/system/team02-data.service ]; then
  systemctl enable team02-data.service
  # no wait: without a data volume it retries every 15 s and Docker stays down
  systemctl start --no-block team02-data.service
  log "data volume: team02-data.service started"
else
  systemctl enable --now docker.service
fi
log "done ($(cat /etc/team02/name))"
