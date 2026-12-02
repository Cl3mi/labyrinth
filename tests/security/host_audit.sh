#!/usr/bin/env bash
# tests/security/host_audit.sh <vm> [--image <repo>@sha256:<digest>]
#
# Audits one Stage 2 VM (ops, app-prod, db-prod, app-staging) after a deploy, over
# SSH as deploy (deploy/scripts/ssh_lib.sh; deploy.sh runs it per VM, the verify
# jobs run it alone). One line per check, "ok ..." or "FAIL ...: expected [...],
# actual [...]"; exit 1 on any deviation, which fails the deploy.
#
#   listen      TCP listeners (`ss -tlnH`): every address outside loopback exactly
#               the expected set, loopback ones only from the expected list
#   env file    /home/deploy/labyrinth/.env mode 0600, owner deploy
#   sshd        effective policy (`sshd -T` via sudo team02-host-facts): key only,
#               no root, AllowUsers = team users + deploy (+ runner on ops)
#   ufw         active, default deny incoming, exactly the VM's rules
#   containers  every container non-root (Alloy and cAdvisor, which need root to
#               read root-owned files, without any capability), cap_drop ALL, not
#               privileged, no published port outside 127.0.0.1
#   image       app VMs: every game container, stopped ones included, on the
#               deployed image (--image or HOST_AUDIT_IMAGE; default: IMAGE in
#               the VM's .env)
#   data        VMs with a data volume: /srv/data mounted with the VM's marker
#
# HOST_AUDIT_ALLOW_LOOPBACK: more allowed loopback listeners (local tests: the
# reverse-forwarded test registry).
# Team users: AUDIT_TEAM_USERS (space separated), default the names of
# infra/team-keys/*.pub. The expected values are written out here, independent of
# infra/ and deploy/, so a change there must be matched here.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
# shellcheck source-path=SCRIPTDIR source=../../deploy/scripts/ssh_lib.sh
source "$REPO/deploy/scripts/ssh_lib.sh"

vm=${1:?usage: host_audit.sh <ops|app-prod|db-prod|app-staging> [--image <ref>]}
shift
image=${HOST_AUDIT_IMAGE:-}
while [ $# -gt 0 ]; do
  case $1 in
    --image) image=${2:?}; shift ;;
    *) echo "unknown argument $1" >&2; exit 2 ;;
  esac
  shift
done

own_ctl=""
if [ -z "${DEPLOY_CTL_DIR:-}" ]; then
  own_ctl=$(mktemp -d)
  export DEPLOY_CTL_DIR=$own_ctl
fi
trap '[ -z "$own_ctl" ] || { close_vm "$vm"; rm -rf "$own_ctl"; }' EXIT

ops=10.1.2.10 vpn=10.98.0.0/16 bridge=172.30.84.0/24
lo_common="127.0.0.53%lo:53 127.0.0.54:53"
# Traefik defines all ten game entry points on every app VM; the ones beyond the
# instance count bind to 127.0.0.1 (staging: 9183-9191), prod uses all ten.
# entrypoints <first port> <count> <address prefix>
entrypoints() { local p; for p in $(seq "$1" $(($1 + $2 - 1))); do printf '%s:%s ' "$3" "$p"; done; }
case $vm in
  app-staging)
    ip=10.1.2.30 data=1 app=1
    listen="0.0.0.0:22 [::]:22 *:9182 $ip:9100 $ip:8899"
    lo="127.0.0.1:8088 $(entrypoints 9183 9 127.0.0.1)"
    rules="22@$ops 9182@$vpn 9182@$ops 9100@$ops 8899@$ops" ;;
  app-prod)
    ip=10.1.2.20 data=0 app=1
    listen="0.0.0.0:22 [::]:22 $(entrypoints 9082 10 '*')$ip:9100 $ip:8899 $ip:8080 $ip:12345"
    lo="127.0.0.1:8088"
    rules="22@$ops 9082:9091@$vpn 9082:9091@$ops 9100@$ops 8899@$ops 8080@$ops 12345@$ops" ;;
  db-prod)
    ip=10.1.2.21 data=1 app=0
    listen="0.0.0.0:22 [::]:22 $ip:5432 $ip:9100 $ip:9187 $ip:12345"
    lo="127.0.0.1:5432"
    rules="22@$ops 5432@10.1.2.20 9100@$ops 9187@$ops 12345@$ops" ;;
  ops)
    ip=10.1.2.10 data=1 app=0
    listen="0.0.0.0:22 [::]:22 *:3000 *:3100 $ip:9100 $ip:8080 $ip:12345"
    lo="127.0.0.1:9090 127.0.0.1:9093 127.0.0.1:9096"
    rules="22@$ops 22@$vpn 3000@$vpn 3100@10.1.2.0/24 9100@$bridge 8080@$bridge 3100@$bridge 12345@$bridge" ;;
  *) echo "unknown VM $vm" >&2; exit 2 ;;
esac

if [ -z "${AUDIT_TEAM_USERS+x}" ]; then
  AUDIT_TEAM_USERS=$(find "$REPO/infra/team-keys" -name '*.pub' -printf '%f\n' 2>/dev/null | sed 's/\.pub$//' | tr '\n' ' ')
fi
users="$AUDIT_TEAM_USERS deploy"
[ "$vm" = ops ] && users="$users runner"

fails=0
expect() {
  if [ "$2" = "$3" ]; then
    echo "ok   $1"
  else
    printf 'FAIL %s: expected [%s], actual [%s]\n' "$1" "$2" "$3"
    fails=$((fails + 1))
  fi
}
sorted() { tr ' ' '\n' | sed '/^$/d' | sort -u | tr '\n' ' ' | sed 's/ $//'; }
is_loopback() { case $1 in 127.* | '[::1]':* | '::1':*) return 0 ;; *) return 1 ;; esac; }

# One SSH call collects everything (as deploy); nothing secret is printed: of
# .env only its mode and owner and the IMAGE line.
facts=$(on_vm "$vm" 'bash -s' <<'REMOTE'
echo "== listen"
ss -tlnH | awk '{print $4}'
echo "== envfile"
stat -c '%a %U' /home/deploy/labyrinth/.env 2>&1 || true
echo "== image"
sed -n "s/^IMAGE='\(.*\)'$/\1/p" /home/deploy/labyrinth/.env 2>/dev/null || true
echo "== hostfacts"
{ sudo -n /usr/local/sbin/team02-host-facts 2>&1 || echo "host-facts failed"; } | sed 's/^/  /'
echo "== containers"
ids=$(docker ps -aq)
if [ -n "$ids" ]; then
  # shellcheck disable=SC2086
  docker inspect -f '{{.Name}}|{{index .Config.Labels "com.docker.compose.project"}}|{{index .Config.Labels "com.docker.compose.service"}}|{{.State.Status}}|{{.Config.User}}|{{join .HostConfig.CapDrop ","}}|{{.HostConfig.Privileged}}|{{range $p, $b := .HostConfig.PortBindings}}{{range $b}}{{$p}}={{.HostIp}}:{{.HostPort}},{{end}}{{end}}|{{.Config.Image}}' $ids
fi
echo "== data"
if mountpoint -q /srv/data; then echo mounted; ls -A /srv/data | grep '^\.team02-' || true; else echo "not mounted"; fi
echo "== end"
REMOTE
)
section() { awk -v s="== $1" '$0 == s {on = 1; next} /^== / {on = 0} on' <<<"$facts"; }

echo "host_audit $vm"

# listening sockets
actual_listen=$(section listen | sorted)
non_lo="" lo_seen=""
for a in $actual_listen; do
  if is_loopback "$a"; then lo_seen="$lo_seen $a"; else non_lo="$non_lo $a"; fi
done
expect "listeners outside loopback" "$(sorted <<<"$listen")" "$(sorted <<<"$non_lo")"
unexpected_lo=""
for a in $lo_seen; do
  case " $lo $lo_common ${HOST_AUDIT_ALLOW_LOOPBACK:-} " in *" $a "*) ;; *) unexpected_lo="$unexpected_lo $a" ;; esac
done
expect "unexpected loopback listeners" "" "$(sorted <<<"$unexpected_lo")"

# env file
expect ".env mode and owner" "600 deploy" "$(section envfile)"

# sshd
hf=$(section hostfacts)
sshd=$(awk '/^  == sshd/ {on = 1; next} /^  == / {on = 0} on {sub(/^  /, ""); print}' <<<"$hf")
for kv in "passwordauthentication no" "kbdinteractiveauthentication no" "permitrootlogin no" \
          "authenticationmethods publickey" "permitemptypasswords no" "x11forwarding no"; do
  expect "sshd $kv" "$kv" "$(grep -i "^${kv%% *} " <<<"$sshd" || true)"
done
expect "sshd allowusers" "$(sorted <<<"$users")" "$(grep -i '^allowusers ' <<<"$sshd" | cut -d' ' -f2- | sorted)"

# ufw
ufw=$(awk '/^  == ufw/ {on = 1; next} /^  == / {on = 0} on {sub(/^  /, ""); print}' <<<"$hf")
expect "ufw active" "Status: active" "$(grep '^Status:' <<<"$ufw" || true)"
expect "ufw default incoming" "deny (incoming)" "$(grep -o 'deny (incoming)' <<<"$ufw" || true)"
expect "ufw rules (port@source)" "$(sorted <<<"$rules")" \
  "$(sed -n 's/^ufw allow from \([^ ]*\) to any port \([^ ]*\) proto tcp.*/\2@\1/p' <<<"$ufw" | sorted)"
expect "ufw rule count" "$(wc -w <<<"$rules" | tr -d ' ')" "$(grep -c '^ufw ' <<<"$ufw" || true)"

# containers
bad_user="" bad_cap="" bad_priv="" bad_port="" games="" bad_image=""
n_ct=0
while IFS='|' read -r name project service state user capdrop priv ports img; do
  [ -n "$name" ] || continue
  n_ct=$((n_ct + 1))
  name=${name#/}
  case "$project/$service" in
    agents/alloy | agents/cadvisor) ;;
    *) case $user in '' | 0 | root | 0:* | root:*) bad_user="$bad_user $name(${user:-image default})" ;; esac ;;
  esac
  case ",$capdrop," in *,ALL,* | *,all,*) ;; *) bad_cap="$bad_cap $name" ;; esac
  [ "$priv" = false ] || bad_priv="$bad_priv $name"
  IFS=',' read -ra binds <<<"$ports"
  for b in "${binds[@]}"; do
    [ -n "$b" ] || continue
    case ${b#*=} in 127.0.0.1:*) ;; *) bad_port="$bad_port $name:$b" ;; esac
  done
  if [ "$app" = 1 ] && [ "$project" = app ] && [[ $service =~ ^game-[0-9]+$ ]]; then
    games="$games $service($state)"
    [ "$img" = "${image:-$(section image)}" ] || bad_image="$bad_image $service($state):$img"
  fi
done <<<"$(section containers)"
echo "     $n_ct container(s)"
expect "containers running as root" "" "$(sorted <<<"$bad_user")"
expect "containers without cap_drop ALL" "" "$(sorted <<<"$bad_cap")"
expect "privileged containers" "" "$(sorted <<<"$bad_priv")"
expect "ports published outside 127.0.0.1" "" "$(sorted <<<"$bad_port")"
if [ "$app" = 1 ]; then
  echo "     game containers:$games"
  expect "game containers present" "yes" "$([ -n "$games" ] && echo yes || echo no)"
  expect "game containers not on ${image:-$(section image)}" "" "$(sorted <<<"$bad_image")"
fi

# data volume
if [ "$data" = 1 ]; then
  expect "/srv/data mounted with marker" "mounted .team02-$vm" "$(section data | tr '\n' ' ' | sed 's/ $//')"
fi

[ "$fails" -eq 0 ] || { echo "host_audit $vm: $fails check(s) failed"; exit 1; }
echo "host_audit $vm: all checks passed"
