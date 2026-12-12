#!/usr/bin/env bash
# render_webhook_url.sh <file>: writes Alertmanager's webhook URL file at deploy
# time, before `docker compose up` (compose.yml mounts it read-only; with
# url_file in alertmanager.yml the URL is in no config file and in no container
# environment).
#
#   URL: $ALERT_WEBHOOK_URL if set (the laptop: the webhook sink), otherwise
#        https://ntfy.sh/$NTFY_TOPIC?template=alertmanager (NTFY_TOPIC from the
#        ops env file, render_env.py <env> ops). The topic is the only secret
#        of a ntfy.sh topic: whoever knows it can read and post.
#   File: mode 0600, owned by 65534 (Alertmanager's user), written in place so
#        a running container's bind mount sees the new content.
#
# A throwaway container (the pinned Alertmanager image, no network) writes and
# chowns the file; the URL reaches it on stdin, never on a command line.
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
file=${1:?usage: render_webhook_url.sh <file>}
dir=$(dirname "$file")
[ -d "$dir" ] || { echo "render_webhook_url: directory $dir does not exist" >&2; exit 1; }
dir=$(cd "$dir" && pwd)
name=$(basename "$file")

if [ -n "${ALERT_WEBHOOK_URL:-}" ]; then
  url=$ALERT_WEBHOOK_URL
else
  topic=${NTFY_TOPIC:?NTFY_TOPIC is not set (ops env file)}
  case $topic in *[!A-Za-z0-9_-]* | "") echo "render_webhook_url: NTFY_TOPIC must be [A-Za-z0-9_-]+" >&2; exit 1 ;; esac
  url="https://ntfy.sh/$topic?template=alertmanager"
fi

image=$(sed -n 's/^ *image: *\(prom\/alertmanager:[^ ]*\).*/\1/p' "$HERE/compose.yml" | head -1)
[ -n "$image" ] || { echo "render_webhook_url: no Alertmanager image in $HERE/compose.yml" >&2; exit 1; }

# root inside with CHOWN, DAC_OVERRIDE and FOWNER only: the directory may belong
# to any user, and a file from an earlier deploy already belongs to 65534
printf '%s' "$url" | docker run --rm -i --network none --read-only --user 0:0 \
  --cap-drop ALL --cap-add CHOWN --cap-add DAC_OVERRIDE --cap-add FOWNER --security-opt no-new-privileges \
  -v "$dir:/out" --entrypoint /bin/sh "$image" -c \
  'set -e; umask 077; f="/out/$1"; cat >"$f"; chmod 0600 "$f"; chown 65534:65534 "$f"' _ "$name"
echo "render_webhook_url: $file written (mode 0600, uid 65534)"
