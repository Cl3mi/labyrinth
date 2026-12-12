#!/usr/bin/env bash
# tests/boot/boot_local.sh <role> [--no-data-disk] [--memory MB] [--extra-disk FILE]...
# tests/boot/boot_local.sh --stop <role>
# tests/boot/boot_local.sh --attach-data <role>
#
# Boots the Stage 2 cloud-init of one VM locally: renders the user data with the
# same module as infra/ (infra/cloud-init) and throwaway test keys, then boots
# the pinned Ubuntu 24.04 cloud image in QEMU (KVM) with a blank second disk as
# data volume, and waits until cloud-init has finished. The VM keeps running;
# assert_host.sh checks it, --stop removes it with all its disks.
#
#   role: app (app-prod), app-staging, db (db-prod), ops
#   --no-data-disk   boot without the data volume; --attach-data hot-plugs it
#                    later (as CloudStack attaches a volume after a replaced VM
#                    has booted)
#   --memory MB      guest memory (default 2048)
#   --extra-disk F   attach the raw image F as one more virtio disk (repeatable;
#                    used to check that disks holding anything are never formatted)
#
# Network (QEMU user mode): the guest gets its real internal address, and the
# host appears to it as ops (10.1.2.10), so SSH and the ufw rules are tested as
# they will be used. The ops VM itself sits in a 10.98.0.0/24 network instead, so
# the host appears as a VPN client there. Forwarded ports on 127.0.0.1: SSH and,
# for app roles, the first game port. Everything lives in tests/out/boot/<role>/
# (state file "vm.env": SSH port, key, addresses).
# shellcheck source-path=SCRIPTDIR
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO="$(cd "$HERE/../.." && pwd)"
source "$REPO/tests/lib/tools.sh"

# Ubuntu 24.04 cloud image, pinned by release and checksum (SHA256SUMS of the release)
IMAGE_URL=https://cloud-images.ubuntu.com/releases/noble/release-20261017/ubuntu-24.04-server-cloudimg-amd64.img
IMAGE_SHA256=04e8f2461a16a44e78a370284471f29616cdd9baf1893df25807b71f985b6c94
CACHE="${XDG_CACHE_HOME:-$HOME/.cache}/labyrinth"
BASE="$CACHE/ubuntu-24.04-20261017-amd64.img"

usage() { sed -n '2,4p' "$0" | sed 's/^# //' >&2; exit 2; }

mode=boot memory=2048 data=1 role="" extra=()
while [ $# -gt 0 ]; do
  case $1 in
    --stop) mode=stop ;;
    --attach-data) mode=attach ;;
    --no-data-disk) data=0 ;;
    --memory) memory=${2:?}; shift ;;
    --extra-disk) extra+=("$(realpath "${2:?}")"); shift ;;
    -*) usage ;;
    *) role=$1 ;;
  esac
  shift
done

# role -> VM name, template, env, guest net, guest address, host address, ports
case $role in
  app) name=app-prod template=app env=prod net=10.1.2.0/24 ip=10.1.2.20 host=10.1.2.10 ssh_port=22201 game_port=9082 has_data=0 ;;
  app-staging) name=app-staging template=app env=staging net=10.1.2.0/24 ip=10.1.2.30 host=10.1.2.10 ssh_port=22202 game_port=9182 has_data=1 ;;
  db) name=db-prod template=db env=prod net=10.1.2.0/24 ip=10.1.2.21 host=10.1.2.10 ssh_port=22203 game_port="" has_data=1 ;;
  ops) name=ops template=ops env=ops net=10.98.0.0/24 ip=10.98.0.15 host=10.98.0.2 ssh_port=22204 game_port="" has_data=1 ;;
  *) usage ;;
esac
case $name in ops) deploy_env=ops ;; app-staging) deploy_env=staging ;; *) deploy_env=production ;; esac
swap=$([ "$name" = app-prod ] && echo false || echo true)

work="$REPO/tests/out/boot/$role"
ctr="s2t-boot-$role"

if [ "$mode" = stop ]; then
  qemu_vm_stop "$ctr" "$work/qemu.pid"
  rm -f "$work"/*.qcow2 "$work"/seed.iso
  echo "boot_local: $role stopped, disks removed"
  exit 0
fi

# shellcheck disable=SC2153 # vm.env sets SSH_PORT, KEY and TEST_USER
ssh_vm() {
  # shellcheck disable=SC1091
  source "$work/vm.env"
  ssh -i "$KEY" -p "$SSH_PORT" -o StrictHostKeyChecking=no -o UserKnownHostsFile=/dev/null \
    -o LogLevel=ERROR -o ConnectTimeout=5 -o BatchMode=yes "$TEST_USER@127.0.0.1" "$@"
}

if [ "$mode" = attach ]; then
  [ -S "$work/monitor.sock" ] || { echo "boot_local: $role is not running" >&2; exit 1; }
  qemu-img create -q -f qcow2 "$work/data.qcow2" 10G
  printf 'drive_add 0 if=none,id=data0,file=%s,format=qcow2\ndevice_add virtio-blk-pci,drive=data0,id=datadisk0\n' \
    "$work/data.qcow2" | socat - "UNIX-CONNECT:$work/monitor.sock" >/dev/null
  echo "boot_local: data disk hot-plugged into $role"
  exit 0
fi

[ -w /dev/kvm ] || { echo "boot_local: /dev/kvm is not usable" >&2; exit 1; }

# the cloud image, downloaded once and checked on every use
mkdir -p "$CACHE"
if [ ! -f "$BASE" ]; then
  curl -fsSL -o "$BASE.part" "$IMAGE_URL"
  mv "$BASE.part" "$BASE"
fi
echo "$IMAGE_SHA256  $BASE" | sha256sum -c --status - || { echo "boot_local: checksum mismatch for $BASE" >&2; exit 1; }

qemu_vm_stop "$ctr" "$work/qemu.pid"
rm -rf "$work"
mkdir -p "$work/keys/team" "$work/keys/deploy" "$work/render"

# throwaway keys: one team user "tester", one deploy key per environment
ssh-keygen -q -t ed25519 -N '' -C "boot-test-tester" -f "$work/keys/tester"
cp "$work/keys/tester.pub" "$work/keys/team/tester.pub"
for e in staging production ops; do
  ssh-keygen -q -t ed25519 -N '' -C "boot-test-deploy-$e" -f "$work/keys/deploy-$e"
done

# user data from the infra module (relative source: tofu reads it in place),
# gzipped as on the real VMs; user-data.txt keeps the plain text
cat >"$work/render/main.tf" <<EOF
module "user_data" {
  source     = "../../../../../infra/cloud-init"
  name       = "$name"
  template   = "$template"
  env        = "$env"
  vm_ip      = "$ip"
  data_disk  = $([ "$has_data" = 1 ] && echo true || echo false)
  swap       = $swap
  team_keys  = { tester = trimspace(file("../keys/tester.pub")) }
  deploy_key = trimspace(file("../keys/deploy-$deploy_env.pub"))
}
output "user_data" {
  value = module.user_data.user_data
}
# as the instances get it (infra/vms.tf): gzip, base64 for the transport
output "user_data_gz" {
  value = base64gzip(module.user_data.user_data)
}
EOF
(
  cd "$work/render"
  tofu init -input=false -no-color >/dev/null
  tofu apply -auto-approve -input=false -no-color >/dev/null
  tofu output -raw user_data >"$work/user-data.txt"
  tofu output -raw user_data_gz | base64 -d >"$work/user-data"
)
printf 'instance-id: boot-%s-%s\nlocal-hostname: team02-%s\n' "$role" "$(date +%s)" "$name" >"$work/meta-data"

(cd "$work" && cloud-localds seed.iso user-data meta-data)
qemu-img create -q -f qcow2 -b "$BASE" -F qcow2 "$work/root.qcow2" 12G
drives=(-drive "file=$work/root.qcow2,if=virtio,format=qcow2"
        -drive "file=$work/seed.iso,media=cdrom,readonly=on")
if [ "$data" = 1 ] && [ "$has_data" = 1 ]; then
  qemu-img create -q -f qcow2 "$work/data.qcow2" 10G
  drives+=(-drive "file=$work/data.qcow2,if=virtio,format=qcow2")
fi

for f in "${extra[@]}"; do
  drives+=(-drive "file=$f,if=virtio,format=raw")
done

fwd="hostfwd=tcp:127.0.0.1:$ssh_port-:22"
game_fwd=""
if [ -n "$game_port" ]; then
  game_fwd=$((ssh_port + 1000))
  fwd="$fwd,hostfwd=tcp:127.0.0.1:$game_fwd-:$game_port"
fi

cat >"$work/vm.env" <<EOF
ROLE=$role
NAME=$name
ENV=$env
GUEST_IP=$ip
HOST_IP=$host
SSH_PORT=$ssh_port
GAME_PORT=$game_port
GAME_FWD_PORT=$game_fwd
MEMORY=$memory
DATA_DISK=$([ "$data" = 1 ] && [ "$has_data" = 1 ] && echo 1 || echo 0)
KEY=$work/keys/tester
DEPLOY_KEY=$work/keys/deploy-$deploy_env
TEST_USER=tester
CONTAINER=$ctr
EOF

start=$SECONDS
qemu_vm_start "$ctr" "$work/qemu.pid" \
  -name "$ctr" -machine pc,accel=kvm -cpu host -smp 2 -m "$memory" \
  "${drives[@]}" \
  -netdev "user,id=n0,net=$net,host=$host,dhcpstart=$ip,$fwd" -device virtio-net-pci,netdev=n0 \
  -monitor "unix:$work/monitor.sock,server,nowait" \
  -serial "file:$work/serial.log" -display none

echo "boot_local: $role ($name) booting, $memory MB, data disk $(grep -c data.qcow2 <<<"${drives[*]}"), ssh 127.0.0.1:$ssh_port"
# SSH up, then cloud-init done (it installs Docker and the other packages)
deadline=$((SECONDS + 900))
vm_alive() {
  if [ -f "$work/qemu.pid" ]; then kill -0 "$(cat "$work/qemu.pid")" 2>/dev/null; return; fi
  [ "$(docker inspect -f '{{.State.Running}}' "$ctr" 2>/dev/null)" = true ] && return
  echo "boot_local: QEMU exited:" >&2
  docker logs "$ctr" 2>&1 | tail -5 >&2
  return 1
}
until ssh_vm true 2>/dev/null; do
  vm_alive || exit 1
  [ $SECONDS -lt $deadline ] || { echo "boot_local: no SSH after 900 s (serial log: $work/serial.log)" >&2; exit 1; }
  sleep 5
done
echo "boot_local: ssh up after $((SECONDS - start)) s"
# (cloud-init status exits non-zero when it finished with errors)
until status=$(ssh_vm cloud-init status 2>/dev/null || true) && [ -n "$status" ] && ! grep -q 'running\|not started' <<<"$status"; do
  [ $SECONDS -lt $deadline ] || { echo "boot_local: cloud-init not finished after 900 s" >&2; exit 1; }
  sleep 5
done
echo "boot_local: cloud-init finished after $((SECONDS - start)) s: $(tr '\n' ' ' <<<"$status")"
