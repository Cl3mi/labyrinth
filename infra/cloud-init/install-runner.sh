#!/usr/bin/env bash
# team02-install-runner <version> <sha256>: downloads the GitHub Actions runner to
# /opt/actions-runner (owned by the user runner) and verifies its checksum before
# unpacking; a mismatch leaves nothing installed. The runner is not registered:
# that needs a one-time registration code from GitHub and is done by hand
# (`sudo -u runner /opt/actions-runner/config.sh ...`).
set -euo pipefail

version=${1:?usage: team02-install-runner <version> <sha256>}
sum=${2:?usage: team02-install-runner <version> <sha256>}
dir=/opt/actions-runner
tarball="actions-runner-linux-x64-$version.tar.gz"
url="https://github.com/actions/runner/releases/download/v$version/$tarball"

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT
curl -fsSL --retry 5 --retry-delay 5 -o "$tmp/$tarball" "$url"
echo "$sum  $tmp/$tarball" | sha256sum -c --status - \
  || { echo "team02-install-runner: checksum mismatch for $tarball" >&2; exit 1; }

install -d -o runner -g runner -m 0750 "$dir"
# root reads the file (the temp directory is private), runner unpacks
# shellcheck disable=SC2024 # the redirect is meant to run as root
sudo -u runner tar -xzf - -C "$dir" <"$tmp/$tarball"
echo "$version" >"$dir/.team02-version"
echo "team02-install-runner: runner $version in $dir (not registered)"
