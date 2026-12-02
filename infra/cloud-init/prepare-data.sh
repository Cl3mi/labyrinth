#!/usr/bin/env bash
# prepare-data.sh <vm-name>: mounts the VM's data volume at /srv/data, fail-closed.
# Run by team02-data.service (retried every 15 s until it succeeds); Docker starts
# only after it succeeded, so Postgres and the monitoring stack never start on an
# empty directory of the root disk.
#
#   - /srv/data already mounted with the label team02-data: ok (only the
#     directories are checked);
#   - a filesystem with the label team02-data exists: mount it (the volume of a
#     replaced VM, attached to the new one); refused if it carries another VM's
#     marker /srv/data/.team02-<other name>;
#   - no such filesystem, and exactly one blank disk (not the root disk, no
#     partitions, no signature of any kind): mkfs.ext4 -L team02-data, mount,
#     write the marker /srv/data/.team02-<vm-name>;
#   - no disk (or more than one blank disk): exit 1, nothing is mounted or created.
# Then the fstab entry (nofail: a missing volume does not stop the boot, it stops
# Docker) and the directories from /etc/team02/data-dirs ("<path> <owner> <mode>").
# DATA_DIRS_FILE, MOUNT_POINT and FSTAB override the paths (tests).
set -euo pipefail

name=${1:?usage: prepare-data.sh <vm-name>}
label=team02-data
mnt=${MOUNT_POINT:-/srv/data}
dirs_file=${DATA_DIRS_FILE:-/etc/team02/data-dirs}
fstab=${FSTAB:-/etc/fstab}

log() { echo "prepare-data: $*"; }
die() { echo "prepare-data: $*" >&2; exit 1; }

# The one disk that may be formatted: a fixed (not removable) disk of at least
# 1 GiB, not read-only, not the disk that holds /, no partitions and no
# filesystem/RAID/LVM/partition-table signature.
blank_disk() {
  local root_src root_disk dev found=()
  root_src=$(findmnt -no SOURCE /)
  root_disk=$(lsblk -no PKNAME "$root_src" 2>/dev/null | head -n1)
  while read -r dev type ro rm size; do
    if [ "$type" != disk ] || [ "$ro" != 0 ] || [ "$rm" != 0 ] || [ "$size" -lt 1073741824 ]; then continue; fi
    [ "${dev#/dev/}" != "$root_disk" ] || continue
    [ "$(lsblk -nro NAME "$dev" | wc -l)" -eq 1 ] || continue
    # blkid -p exits 2 when it finds no signature at all
    if blkid -p "$dev" >/dev/null 2>&1; then continue; fi
    found+=("$dev")
  done < <(lsblk -dbnpo NAME,TYPE,RO,RM,SIZE)
  if [ "${#found[@]}" -eq 1 ]; then
    echo "${found[0]}"
  elif [ "${#found[@]}" -gt 1 ]; then
    die "more than one blank disk (${found[*]}), refusing to choose"
  else
    return 1
  fi
}

check_marker() {
  local m
  for m in "$mnt"/.team02-*; do
    [ -e "$m" ] || continue
    if [ "$(basename "$m")" != ".team02-$name" ]; then
      umount "$mnt"
      die "the volume with label $label belongs to ${m##*/.team02-}, not to $name: unmounted"
    fi
  done
}

if mountpoint -q "$mnt"; then
  src=$(findmnt -no SOURCE "$mnt")
  [ "$(blkid -o value -s LABEL "$src" 2>/dev/null)" = "$label" ] \
    || die "$mnt is mounted from $src, which is not the $label volume"
  log "$mnt already mounted from $src"
else
  udevadm settle || true
  dev=$(blkid -L "$label" 2>/dev/null || true)
  if [ -n "$dev" ]; then
    mkdir -p "$mnt"
    mount -t ext4 "$dev" "$mnt"
    check_marker
    log "mounted the existing volume $dev ($label) at $mnt"
  elif dev=$(blank_disk); then
    log "formatting the blank disk $dev as ext4, label $label"
    mkfs.ext4 -q -L "$label" "$dev"
    mkdir -p "$mnt"
    mount -t ext4 "$dev" "$mnt"
    touch "$mnt/.team02-$name"
    log "mounted the new volume $dev at $mnt, marker .team02-$name"
  else
    die "no data volume (no filesystem labelled $label and no blank disk): Docker stays stopped"
  fi
fi

if ! grep -q "^LABEL=${label}[[:space:]]" "$fstab"; then
  echo "LABEL=$label $mnt ext4 defaults,nofail,x-systemd.device-timeout=10s 0 2" >>"$fstab"
  systemctl daemon-reload || true
fi

if [ -f "$dirs_file" ]; then
  while read -r path owner mode; do
    case $path in '' | '#'*) continue ;; esac
    install -d -o "${owner%%:*}" -g "${owner##*:}" -m "$mode" "$path"
  done <"$dirs_file"
fi
log "ok"
