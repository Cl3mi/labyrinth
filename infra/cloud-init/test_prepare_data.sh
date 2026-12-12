#!/usr/bin/env bash
# prepare-data.sh against stubbed system tools (lsblk, blkid, wipefs, cmp, mkfs,
# mount, ...): which disk states lead to mkfs and which refuse with exit 1 without
# touching anything. The stubs answer from STUB_* variables and log mkfs/mount
# calls; the real disk cases run in the boot level (F-10).
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
script="$HERE/prepare-data.sh"
tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
fails=0

mkdir -p "$tmp/bin"
cat >"$tmp/bin/stub" <<'STUB'
#!/usr/bin/env bash
# one stub for every tool, dispatched on its name
log="$STUB_DIR/calls.log"
case $(basename "$0") in
  mountpoint) exit 1 ;;
  findmnt) echo /dev/vda1 ;;
  lsblk)
    case "$*" in
      "-no PKNAME /dev/vda1") echo vda ;;
      "-dbnpo NAME,TYPE,RO,RM,SIZE") cat "$STUB_DIR/disks" ;;
      "-nro NAME "*) dev=${!#}; echo "${dev#/dev/}"; [ "${STUB_PARTED:-}" != "$dev" ] || echo "${dev#/dev/}1" ;;
    esac ;;
  blkid)
    if [ "$1" = -L ]; then
      if [ -e "$STUB_DIR/settled" ] && [ -n "${STUB_LABEL_LATE:-}" ]; then echo "$STUB_LABEL_LATE"; exit 0; fi
      [ -n "${STUB_LABEL:-}" ] && { echo "$STUB_LABEL"; exit 0; }
      exit 2
    fi
    if [ "$1" = -p ]; then exit "${STUB_BLKID_RC:-2}"; fi
    exit 2 ;;
  udevadm) # the second settle is the one right before mkfs
           n=$(cat "$STUB_DIR/settles" 2>/dev/null || echo 0); echo $((n + 1)) >"$STUB_DIR/settles"
           [ "$((n + 1))" -ge 2 ] && touch "$STUB_DIR/settled"; exit 0 ;;
  wipefs) printf '%s' "${STUB_WIPEFS:-}"; exit "${STUB_WIPEFS_RC:-0}" ;;
  cmp) exit "${STUB_CMP_RC:-0}" ;;
  mkfs.ext4) echo "mkfs $*" >>"$log" ;;
  mount) echo "mount $*" >>"$log" ;;
  umount|systemctl|install) echo "$(basename "$0") $*" >>"$log" ;;
esac
exit 0
STUB
chmod +x "$tmp/bin/stub"
for t in mountpoint findmnt lsblk blkid udevadm wipefs cmp mkfs.ext4 mount umount systemctl install; do
  ln -s stub "$tmp/bin/$t"
done

GIB=1073741824
# case <name> <expected exit> <expected mkfs: yes|no> <disks lines> [VAR=value...]
case_() {
  local what=$1 want=$2 want_mkfs=$3 disks=$4 rc=0 d="$tmp/case" got_mkfs
  shift 4
  rm -rf "$d"
  mkdir -p "$d/mnt"
  printf '%b' "$disks" >"$d/disks"
  : >"$d/fstab"
  env PATH="$tmp/bin:$PATH" STUB_DIR="$d" MOUNT_POINT="$d/mnt" FSTAB="$d/fstab" DATA_DIRS_FILE=/nonexistent "$@" \
    "$script" db-prod >"$d/out" 2>&1 || rc=$?
  got_mkfs=$(grep -q '^mkfs' "$d/calls.log" 2>/dev/null && echo yes || echo no)
  if [ "$rc" = "$want" ] && [ "$got_mkfs" = "$want_mkfs" ]; then
    echo "ok   $what: exit $rc, mkfs $got_mkfs"
  else
    echo "FAIL $what: expected exit $want / mkfs $want_mkfs, actual exit $rc / mkfs $got_mkfs"
    sed 's/^/     /' "$d/out"
    fails=$((fails + 1))
  fi
}

root="/dev/vda disk 0 0 $((12 * GIB))\n"
blank="/dev/vdb disk 0 0 $((10 * GIB))\n"
case_ "blank disk"                       0 yes "$root$blank"
case_ "signature found (blkid -p 0)"      1 no  "$root$blank" STUB_BLKID_RC=0
case_ "blkid -p exit 4"                   1 no  "$root$blank" STUB_BLKID_RC=4
case_ "blkid -p exit 8"                   1 no  "$root$blank" STUB_BLKID_RC=8
case_ "blkid -p open error (exit 1)"      1 no  "$root$blank" STUB_BLKID_RC=1
case_ "wipefs prints a signature"         1 no  "$root$blank" STUB_WIPEFS="offset 0x0 xfs"
case_ "wipefs fails"                      1 no  "$root$blank" STUB_WIPEFS_RC=1
case_ "first MiB not zero (cmp 1)"        1 no  "$root$blank" STUB_CMP_RC=1
case_ "read error (cmp 2)"                1 no  "$root$blank" STUB_CMP_RC=2
case_ "label appears after settle"        1 no  "$root$blank" STUB_LABEL_LATE=/dev/vdc
case_ "no data disk"                      1 no  "$root"
case_ "two blank disks"                   1 no  "$root$blank/dev/vdc disk 0 0 $((10 * GIB))\n"
case_ "only removable and small disks"    1 no  "$root/dev/fd0 disk 0 1 4096\n/dev/vdd disk 0 0 4096\n"
case_ "read-only disk"                    1 no  "$root/dev/vdb disk 1 0 $((10 * GIB))\n"
case_ "partitioned disk"                  1 no  "$root$blank" STUB_PARTED=/dev/vdb
case_ "existing team02-data volume"       0 no  "$root$blank" STUB_LABEL=/dev/vdb

[ "$fails" -eq 0 ] || { echo "$fails failed"; exit 1; }
echo "all prepare-data cases passed"
