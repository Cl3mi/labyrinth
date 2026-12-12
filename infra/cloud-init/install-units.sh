#!/usr/bin/env bash
# team02-install-units: installs the deploy's systemd units. The deploy user (no
# general sudo) may run exactly this command, without arguments (sudoers drop-in
# /etc/sudoers.d/team02-deploy). It takes the files in /opt/labyrinth/units
# (owned by deploy, filled by the deploy) named labyrinth-<name>.service or
# labyrinth-<name>.timer, refuses the whole run on any other name, any symlink or
# anything that is not a regular file, installs them root-owned (0644) into
# /etc/systemd/system, reloads systemd and enables and starts every installed
# timer. The files are first copied without following links into a private
# root-owned directory and checked there, so they cannot be swapped during the
# checks. The copy is made by deploy (runuser), so root never opens a path in the
# deploy-owned directory itself (a hardlink deploy planted to a file it cannot read
# stays unreadable to the copy).
set -euo pipefail
PATH=/usr/sbin:/usr/bin:/sbin:/bin
umask 022

src=/opt/labyrinth/units
dst=/etc/systemd/system
die() { echo "team02-install-units: $*" >&2; exit 1; }

[ $# -eq 0 ] || die "takes no arguments"
if [ ! -d "$src" ] || [ -L "$src" ]; then die "$src is not a directory"; fi

stage=$(mktemp -d)
trap 'rm -rf "$stage"' EXIT
# deploy reads the directory (tar keeps symlinks as symlinks, refused below), root
# unpacks into its private directory without taking deploy's ownership
runuser -u deploy -- tar -C "$src" -cf - . | tar -C "$stage" -xf - --no-same-owner --no-same-permissions

units=()
timers=()
shopt -s nullglob dotglob
for f in "$stage"/*; do
  name=${f##*/}
  [ ! -L "$f" ] || die "refusing the symlink $name"
  [ -f "$f" ] || die "refusing $name: not a regular file"
  [[ $name =~ ^labyrinth-[a-z0-9][a-z0-9-]*\.(service|timer)$ ]] || die "refusing $name: only labyrinth-<name>.service|timer"
  units+=("$name")
  [[ $name == *.timer ]] && timers+=("$name")
done
[ "${#units[@]}" -gt 0 ] || die "no units in $src"

for name in "${units[@]}"; do
  install -m 0644 -o root -g root "$stage/$name" "$dst/$name"
  echo "team02-install-units: installed $name"
done
systemctl daemon-reload
for t in "${timers[@]}"; do
  systemctl enable --now "$t"
  echo "team02-install-units: enabled $t"
done
