#!/usr/bin/env bash
# test_rootfs_metrics.sh: rootfs_metrics.sh writes both metrics with the right
# names and numbers, atomically (no temp file left, file replaced on a second run).
# shellcheck source-path=SCRIPTDIR
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
dir=$(mktemp -d)
trap 'rm -rf "$dir"' EXIT

TEXTFILE_DIR=$dir "$HERE/rootfs_metrics.sh"
f=$dir/node_rootfs.prom
[ -f "$f" ] || { echo "no $f" >&2; exit 1; }
[ "$(find "$dir" -mindepth 1 | wc -l)" -eq 1 ] || { echo "temp file left behind:" >&2; ls -A "$dir" >&2; exit 1; }

size=$(sed -n 's/^node_rootfs_size_bytes \([0-9][0-9]*\)$/\1/p' "$f")
avail=$(sed -n 's/^node_rootfs_avail_bytes \([0-9][0-9]*\)$/\1/p' "$f")
if [ -z "$size" ] || [ -z "$avail" ]; then echo "metric lines missing or malformed:" >&2; cat "$f" >&2; exit 1; fi
if [ "$size" -le 0 ] || [ "$avail" -gt "$size" ]; then echo "implausible values size=$size avail=$avail" >&2; exit 1; fi
expect=$(df -B1 --output=size / | tail -n 1 | tr -d ' ')
[ "$size" = "$expect" ] || { echo "size $size != df $expect" >&2; exit 1; }
for m in size avail; do
  grep -q "^# TYPE node_rootfs_${m}_bytes gauge\$" "$f" || { echo "TYPE line for $m missing" >&2; exit 1; }
done
! grep -q node_filesystem "$f" || { echo "must not use node_filesystem_* names" >&2; exit 1; }

# a second run replaces the file; a bad path fails without touching it
TEXTFILE_DIR=$dir "$HERE/rootfs_metrics.sh"
before=$(cat "$f")
[ "$(find "$dir" -mindepth 1 | wc -l)" -eq 1 ] || { echo "temp file left after second run" >&2; exit 1; }
if TEXTFILE_DIR=$dir ROOT_PATH=/nonexistent-path "$HERE/rootfs_metrics.sh" 2>/dev/null; then
  echo "a bad path must fail" >&2; exit 1
fi
[ "$(find "$dir" -mindepth 1 | wc -l)" -eq 1 ] || { echo "failed run left files" >&2; exit 1; }
[ "$(cat "$f")" = "$before" ] || { echo "failed run damaged the file" >&2; exit 1; }
echo "node_rootfs_size_bytes=$size node_rootfs_avail_bytes=$avail"
