#!/usr/bin/env bash
# Writes the size and free space of the root filesystem as node-exporter textfile
# metrics. node-exporter runs in a container that must not mount the host's `/`
# (the Docker socket lives below it), so it cannot see the root disk itself; this
# script runs on the host, started every 60 s by labyrinth-rootfs-metrics.timer.
#   node_rootfs_size_bytes   size of /
#   node_rootfs_avail_bytes  space available to unprivileged users on /
# TEXTFILE_DIR (default /var/lib/node_exporter/textfile) is node-exporter's
# --collector.textfile.directory; ROOT_PATH (default /) is what df measures.
set -euo pipefail

dir=${TEXTFILE_DIR:-/var/lib/node_exporter/textfile}
path=${ROOT_PATH:-/}

read -r size avail < <(df -B1 --output=size,avail "$path" | tail -n 1)
case $size$avail in
  *[!0-9]* | "") echo "unexpected df output for $path: '$size' '$avail'" >&2; exit 1 ;;
esac

# the collector reads *.prom only; write a hidden temp file in the same directory
# and rename it, so node-exporter never sees a half-written file
tmp=$(mktemp "$dir/.node_rootfs.XXXXXX")
trap 'rm -f "$tmp"' EXIT
cat >"$tmp" <<PROM
# HELP node_rootfs_size_bytes Size of the root filesystem.
# TYPE node_rootfs_size_bytes gauge
node_rootfs_size_bytes $size
# HELP node_rootfs_avail_bytes Space available on the root filesystem.
# TYPE node_rootfs_avail_bytes gauge
node_rootfs_avail_bytes $avail
PROM
chmod 0644 "$tmp"
mv -f "$tmp" "$dir/node_rootfs.prom"
