#!/usr/bin/env bash
# tests/boot/assert_host.sh <role>: checks a VM booted by boot_local.sh over SSH
# (as the test team user, with sudo). The expected values are written out here,
# independently of infra/cloud-init, so a change there must be matched here:
#   cloud-init finished without errors; the host key fingerprint on the console
#   login screen; users and groups; no password hash for
#   any user; the effective sshd configuration; the ufw rule set (exactly); Docker
#   running with the log options and live-restore; /srv/data mounted from the
#   team02-data volume with the marker and the stack directories; swap; the
#   unattended upgrades; age; the root-disk metrics timer; role extras (autoscaler
#   directories, the runner on ops).
# One line per check: "ok ..." or "FAIL ...: expected [...], actual [...]".
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
role=${1:?usage: assert_host.sh <role>}
work="$REPO/tests/out/boot/$role"
# shellcheck disable=SC1091
source "$work/vm.env"
fails=0

vm() {
  ssh -i "$KEY" -p "$SSH_PORT" -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null \
    -o LogLevel=ERROR -o ConnectTimeout=10 -o BatchMode=yes "$TEST_USER@127.0.0.1" "$@"
}
expect() {
  if [ "$2" = "$3" ]; then
    echo "ok   $1"
  else
    printf 'FAIL %s: expected [%s], actual [%s]\n' "$1" "$2" "$3"
    fails=$((fails + 1))
  fi
}
sorted() { tr ' ' '\n' | sed '/^$/d' | sort | tr '\n' ' ' | sed 's/ $//'; }

ops=10.1.2.10 vpn=10.98.0.0/16
case $NAME in
  app-prod)
    rules="22@$ops 9082:9091@$vpn 9082:9091@$ops 9100@$ops 8899@$ops 8080@$ops 12345@$ops"
    users="tester deploy" swap=0 data=0 ;;
  app-staging)
    rules="22@$ops 9182@$vpn 9182@$ops 9100@$ops 8899@$ops"
    users="tester deploy" swap=1 data=1 dirs="/srv/data/postgres:70:70:700" ;;
  db-prod)
    rules="22@$ops 5432@10.1.2.20 9100@$ops 9187@$ops 12345@$ops"
    users="tester deploy" swap=1 data=1 dirs="/srv/data/postgres:70:70:700" ;;
  ops)
    rules="22@$ops 22@$vpn 3000@$vpn 3100@10.1.2.0/24 9100@172.30.84.0/24 8080@172.30.84.0/24 3100@172.30.84.0/24 12345@172.30.84.0/24"
    users="tester deploy runner" swap=1 data=1
    dirs="/srv/data/prometheus:65534:65534:755 /srv/data/prometheus-targets:deploy:deploy:755 /srv/data/alertmanager:65534:65534:755 /srv/data/alertmanager-secret:deploy:deploy:700 /srv/data/loki:10001:10001:755 /srv/data/grafana:472:472:755" ;;
  *) echo "unknown VM $NAME" >&2; exit 2 ;;
esac

# cloud-init
expect "cloud-init status" "status: done" "$(vm cloud-init status 2>&1 | head -1)"
expect "hostname" "team02-$NAME" "$(vm hostname)"

# host key fingerprint on the console login screen (/etc/issue.d): the ED25519
# line must be the fingerprint of the key the VM presents on its SSH port (read
# from the host side, independently of the VM)
presented=$(ssh-keyscan -T 10 -t ed25519 -p "$SSH_PORT" 127.0.0.1 2>/dev/null | grep -v '^#' | ssh-keygen -l -f - | awk '{print $2}')
expect "console issue file: ED25519 fingerprint = presented host key" "$presented" \
  "$(vm "grep '(ED25519)\$' /etc/issue.d/team02-hostkey.issue | awk '{print \$2}'")"
expect "console issue file: readable by getty" "root 644" "$(vm "stat -c '%U %a' /etc/issue.d/team02-hostkey.issue")"

# users: team user with sudo, deploy with docker only, runner with neither
human=$(vm "awk -F: '\$3 >= 1000 && \$3 < 60000 {print \$1}' /etc/passwd" | sorted)
expect "login users (uid >= 1000)" "$(sorted <<<"$users")" "$human"
expect "groups of tester" "sudo tester" "$(vm id -nG tester | sorted)"
expect "groups of deploy" "deploy docker" "$(vm id -nG deploy | sorted)"
if [ "$NAME" = ops ]; then
  expect "groups of runner" "runner" "$(vm id -nG runner | sorted)"
  expect "sudo rights of runner" "none" "$(vm "sudo -l -U runner | grep -q 'may run' && echo some || echo none")"
fi
expect "users with a password hash" "" "$(vm "sudo awk -F: '\$2 !~ /^[!*]/ {print \$1}' /etc/shadow" | sorted)"
expect "deploy key options" 'from="10.1.2.10",no-agent-forwarding,no-port-forwarding,no-pty' \
  "$(vm "sudo cut -d' ' -f1 /home/deploy/.ssh/authorized_keys" | sort -u | tr '\n' ' ' | sed 's/ $//')"

# deploy's sudo: exactly the unit installer and the host facts without arguments,
# nothing else
expect "sudo -l of deploy" '(root) NOPASSWD: /usr/local/sbin/team02-install-units "", /usr/local/sbin/team02-host-facts ""' \
  "$(vm "sudo -u deploy sudo -n -l 2>&1" | sed -n '/may run the following commands/,$p' | sed '1d; s/^ *//; /^$/d' | tr '\n' '|' | sed 's/|$//')"
expect "deploy: sudo of anything else" "refused" "$(vm "sudo -u deploy sudo -n true >/dev/null 2>&1 && echo allowed || echo refused")"
expect "deploy: unit installer with an argument" "refused" \
  "$(vm "sudo -u deploy sudo -n /usr/local/sbin/team02-install-units /tmp >/dev/null 2>&1 && echo allowed || echo refused")"
expect "unit installer owner and mode" "root:root 755" "$(vm "stat -c '%U:%G %a' /usr/local/sbin/team02-install-units")"
expect "host facts owner and mode" "root:root 755" "$(vm "stat -c '%U:%G %a' /usr/local/sbin/team02-host-facts")"
expect "deploy: host facts" "0 Status: active" \
  "$(vm "sudo -u deploy sudo -n /usr/local/sbin/team02-host-facts >/tmp/facts 2>&1; echo \$? \$(grep '^Status:' /tmp/facts); rm -f /tmp/facts")"
expect "deploy: host facts with an argument" "refused" \
  "$(vm "sudo -u deploy sudo -n /usr/local/sbin/team02-host-facts x >/dev/null 2>&1 && echo allowed || echo refused")"
# the installer: a valid timer is installed and started; a symlink or a foreign
# name refuses the whole run
vm "sudo -u deploy sh -c 'cd /opt/labyrinth/units && rm -f ./* && printf \"[Unit]\nDescription=t\n[Service]\nType=oneshot\nExecStart=/bin/true\n\" >labyrinth-boottest.service && printf \"[Timer]\nOnBootSec=1h\n[Install]\nWantedBy=timers.target\n\" >labyrinth-boottest.timer'"
expect "unit installer: valid units" "0 active root" \
  "$(vm "sudo -u deploy sudo -n /usr/local/sbin/team02-install-units >/dev/null 2>&1; echo \$? \$(systemctl is-active labyrinth-boottest.timer) \$(stat -c %U /etc/systemd/system/labyrinth-boottest.service)")"
vm "sudo -u deploy ln -sf /etc/shadow /opt/labyrinth/units/labyrinth-leak.service"
expect "unit installer: symlink refused" "1 absent" \
  "$(vm "sudo -u deploy sudo -n /usr/local/sbin/team02-install-units >/dev/null 2>&1; echo \$? \$(test -e /etc/systemd/system/labyrinth-leak.service && echo present || echo absent)")"
vm "sudo -u deploy sh -c 'rm -f /opt/labyrinth/units/labyrinth-leak.service; echo x >/opt/labyrinth/units/ssh.service'"
expect "unit installer: foreign name refused" "1" \
  "$(vm "sudo -u deploy sudo -n /usr/local/sbin/team02-install-units >/dev/null 2>&1; echo \$?")"
vm "sudo -u deploy rm -f /opt/labyrinth/units/ssh.service /opt/labyrinth/units/labyrinth-boottest.service /opt/labyrinth/units/labyrinth-boottest.timer"

# effective sshd configuration
sshd=$(vm "sudo sshd -T")
for kv in "passwordauthentication no" "kbdinteractiveauthentication no" "permitrootlogin no" \
          "authenticationmethods publickey" "permitemptypasswords no" "x11forwarding no"; do
  expect "sshd $kv" "$kv" "$(grep -i "^${kv%% *} " <<<"$sshd" || true)"
done
expect "sshd allowusers" "$(sorted <<<"$users")" "$(grep -i '^allowusers ' <<<"$sshd" | cut -d' ' -f2- | sorted)"

# ufw: active, default deny inbound, exactly the expected rules (tcp)
status=$(vm "sudo ufw status verbose")
expect "ufw active" "Status: active" "$(grep '^Status:' <<<"$status")"
expect "ufw default incoming" "deny (incoming)" "$(grep -o 'deny (incoming)' <<<"$status")"
actual_rules=$(vm "sudo ufw show added" | sed -n 's/^ufw allow from \([^ ]*\) to any port \([^ ]*\) proto tcp.*/\2@\1/p' | sorted)
expect "ufw rules (port@source)" "$(sorted <<<"$rules")" "$actual_rules"
expect "ufw rule count" "$(wc -w <<<"$rules")" "$(vm "sudo ufw show added" | grep -c '^ufw ')"
# Alloy's metrics (12345): Prometheus on ops scrapes Alloy on every VM that runs
# it, from 10.1.2.10, on ops itself from the ops bridge; app-staging runs no Alloy
case $NAME in
  ops) want12345="12345@172.30.84.0/24" ;;
  db-prod | app-prod) want12345="12345@$ops" ;;
  *) want12345="" ;;
esac
expect "ufw rule for 12345 (Alloy) on $NAME" "$want12345" "$(tr ' ' '\n' <<<"$actual_rules" | grep '^12345@' || true)"

# Docker (on data roles it may start only after the volume is mounted)
for _ in $(seq 1 24); do
  [ "$(vm systemctl is-active docker 2>/dev/null || true)" = active ] && break
  sleep 5
done
expect "docker.service" "active" "$(vm systemctl is-active docker || true)"
expect "docker major version" "29" "$(vm "sudo docker version -f '{{.Server.Version}}'" | cut -d. -f1)"
expect "docker logging" "json-file map[max-file:3 max-size:10m tag:{{.Name}}]" \
  "$(vm "sudo docker info -f '{{.LoggingDriver}}'") $(vm "sudo python3 -c 'import json; print(\"map[\" + \" \".join(f\"{k}:{v}\" for k, v in sorted(json.load(open(\"/etc/docker/daemon.json\"))[\"log-opts\"].items())) + \"]\")'")"
expect "docker live-restore" "true" "$(vm "sudo docker info -f '{{.LiveRestoreEnabled}}'")"
expect "docker compose plugin" "yes" "$(vm "docker compose version >/dev/null 2>&1 && echo yes || echo no")"

# data volume
if [ "$data" = 1 ]; then
  expect "/srv/data source label" "team02-data ext4" "$(vm "findmnt -no SOURCE /srv/data | xargs -r sudo blkid -o value -s LABEL; findmnt -no FSTYPE /srv/data" | tr '\n' ' ' | sed 's/ $//')"
  expect "/srv/data marker" ".team02-$NAME" "$(vm "ls -A /srv/data | grep '^\.team02-'" || true)"
  expect "fstab entry" "LABEL=team02-data /srv/data ext4 defaults,nofail,x-systemd.device-timeout=10s 0 2" "$(vm "grep '^LABEL=team02-data' /etc/fstab")"
  expect "docker drop-in" "/srv/data" "$(vm "systemctl show -p RequiresMountsFor --value docker")"
  for d in $dirs; do
    IFS=: read -r path owner group mode <<<"$d"
    fmt='%u:%g %a'
    case $owner in *[!0-9]*) fmt='%U:%G %a' ;; esac
    expect "directory $path" "$owner:$group $mode" "$(vm "sudo stat -c '$fmt' $path 2>&1")"
  done
else
  expect "/srv/data not a mount" "no" "$(vm "mountpoint -q /srv/data && echo yes || echo no")"
fi

# swap
if [ "$swap" = 1 ]; then
  expect "swap >= 1 GiB" "yes" "$(vm "awk '/SwapTotal/ {print (\$2 >= 1000000) ? \"yes\" : \"no\"}' /proc/meminfo")"
else
  expect "no swap" "0" "$(vm "awk '/SwapTotal/ {print \$2}' /proc/meminfo")"
fi

# unattended upgrades, age, root-disk metrics
expect "unattended-upgrades" "1 1 enabled" \
  "$(vm "apt-config dump APT::Periodic::Update-Package-Lists APT::Periodic::Unattended-Upgrade | grep -o '\"1\"' | tr -d '\"' | tr '\n' ' '; systemctl is-enabled unattended-upgrades")"
expect "age installed" "yes" "$(vm "command -v age >/dev/null && echo yes || echo no")"
expect "rootfs metrics timer" "active" "$(vm systemctl is-active labyrinth-rootfs-metrics.timer)"
for _ in $(seq 1 12); do vm "test -s /var/lib/node_exporter/textfile/node_rootfs.prom" && break; sleep 5; done
expect "rootfs metrics file" "node_rootfs_avail_bytes node_rootfs_size_bytes" \
  "$(vm "grep -o '^node_rootfs_[a-z_]*' /var/lib/node_exporter/textfile/node_rootfs.prom" | sorted)"

case $NAME in
  app-*)
    expect "autoscaler directories" "deploy deploy" "$(vm "stat -c %U /etc/labyrinth /opt/labyrinth/autoscaler" | tr '\n' ' ' | sed 's/ $//')" ;;
  ops)
    expect "runner version" "2.338.2" "$(vm "sudo cat /opt/actions-runner/.team02-version")"
    expect "runner owner" "runner" "$(vm "stat -c %U /opt/actions-runner/config.sh")"
    expect "runner not registered" "no" "$(vm "sudo test -e /opt/actions-runner/.runner && echo yes || echo no")"
    # the registration commands of infra/README.md work as written: config.sh runs
    # as runner from its directory (its .NET dependencies are present); it writes
    # svc.sh from bin/systemd.svc.sh.template when it registers
    expect "runner config.sh runs as runner" "2.338.2" \
      "$(vm "sudo -u runner bash -c 'cd /opt/actions-runner && ./config.sh --version' 2>&1 | tail -1")"
    expect "runner svc.sh template present (config.sh writes svc.sh from it)" "yes" \
      "$(vm "test -f /opt/actions-runner/bin/systemd.svc.sh.template && echo yes || echo no")" ;;
esac

[ "$fails" -eq 0 ] || { echo "assert_host $role: $fails check(s) failed"; exit 1; }
echo "assert_host $role: all checks passed"
