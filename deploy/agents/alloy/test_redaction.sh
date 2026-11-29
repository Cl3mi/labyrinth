#!/usr/bin/env bash
# test_redaction.sh: the Alloy pipeline (config.alloy) against a throwaway Loki.
# Fixtures are Docker json-file lines in a fake /var/lib/docker/containers:
#   - one line per log statement in the server code that passes getUsername(),
#     built from `grep -rn 'log\..*getUsername' Labyrinth.Server/src/main` at test
#     time (name Zelda, other arguments a dummy), so a new statement is covered
#     without touching this file;
#   - a stack trace, a NetBird address, an identifierToken, a flood of 500 lines.
# Asserts through the Loki API: every fixture line arrived, no stored line holds the
# name, the address or the token, stack frames are gone, the flood is cut to the
# configured rate (burst 100 + 50/s).
# ALLOY_CONFIG overrides the pipeline file (used to check that the assertions fail
# without the masking stage). Containers and network: s2t-red-* (removed on exit).
# shellcheck source-path=SCRIPTDIR source=../../../tests/lib/common.sh source=../../../tests/lib/tools.sh
set -euo pipefail

HERE="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_ROOT="$(cd "$HERE/../../.." && pwd)"
source "$REPO_ROOT/tests/lib/common.sh"
source "$REPO_ROOT/tests/lib/tools.sh"

P=s2t-red
CONFIG=${ALLOY_CONFIG:-$HERE/config.alloy}
ALLOY_IMAGE=$(sed -n 's/^ *image: *\(grafana\/alloy:[^ ]*\).*/\1/p' "$HERE/../compose.yml" | head -1)
[ -n "$ALLOY_IMAGE" ] || { echo "no Alloy image in deploy/agents/compose.yml" >&2; exit 1; }
WORK=$(mktemp -d)
NAME=Zelda
IP=10.98.4.17
TOKEN=tok-9f8e7d6c5b4a

# shellcheck disable=SC2317 # runs from the EXIT trap
cleanup() {
  local rc=$?
  docker rm -f "$P-alloy" "$P-loki" >/dev/null 2>&1 || true
  docker network rm "$P-net" >/dev/null 2>&1 || true
  rm -rf "$WORK"
  exit "$rc"
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

# --- fixtures from the code ---------------------------------------------------
python3 - "$REPO_ROOT" "$NAME" >"$WORK/statements.txt" <<'PY'
import re, subprocess, sys
root, name = sys.argv[1:3]
out = subprocess.run(["grep", "-rn", r"log\..*getUsername", "Labyrinth.Server/src/main"],
                     cwd=root, capture_output=True, text=True, check=True).stdout
def split_args(s):
    args, depth, cur, q = [], 0, "", None
    i = 0
    while i < len(s):
        c = s[i]
        if q:
            cur += c
            if c == "\\":
                i += 1; cur += s[i]
            elif c == q:
                q = None
        elif c in "\"'":
            q = c; cur += c
        elif c in "([{":
            depth += 1; cur += c
        elif c in ")]}":
            depth -= 1; cur += c
        elif c == "," and depth == 0:
            args.append(cur.strip()); cur = ""
        else:
            cur += c
        i += 1
    args.append(cur.strip())
    return args
for line in out.splitlines():
    m = re.search(r'log\.\w+\((".*")(.*)\);\s*$', line.split(":", 2)[2])
    if not m:
        sys.exit("cannot parse: " + line)
    fmt, rest = m.group(1), m.group(2)
    # the format literal ends at the last quote that is followed by , or end
    args = split_args('"' + fmt[1:-1] + '"' + rest)
    text, params = args[0][1:-1].replace('\\"', '"'), args[1:]
    parts = text.split("{}")
    res = parts[0]
    for i, tail in enumerate(parts[1:]):
        a = params[i] if i < len(params) else ""
        res += (name if "getUsername()" in a else "7") + tail
    print(res)
PY
N=$(wc -l <"$WORK/statements.txt")
[ "$N" -ge 29 ] || { echo "expected at least 29 log statements with getUsername(), found $N" >&2; exit 1; }
echo "fixtures: $N log statements with getUsername()"

dir=$WORK/containers/abc123
mkdir -p "$dir"
python3 - "$WORK/statements.txt" "$dir/abc123-json.log" "$IP" "$TOKEN" "$NAME" <<'PY'
import json, sys, datetime
stmts, dest, ip, token, name = sys.argv[1:6]
def ts():
    return datetime.datetime.now(datetime.timezone.utc).strftime("%Y-%m-%dT%H:%M:%S.%fZ").replace("000Z", "Z")[:-1] + "000Z"
def rec(tag, msg):
    return json.dumps({"log": msg + "\n", "stream": "stdout", "time": ts(), "attrs": {"tag": tag}})
lines = []
for i, s in enumerate(open(stmts).read().splitlines()):
    lines.append(rec("game-1", f"2026-11-29T10:00:00.000Z  INFO 1 --- [main] fixture [fx{i:03d}] : {s}"))
lines += [
    rec("game-1", f"2026-11-29T10:00:01.000Z ERROR 1 --- [main] fixture [tr001] : request failed"),
    rec("game-1", "java.lang.IllegalStateException: boom"),
    rec("game-1", "\tat labyrinth.server.Foo.bar(Foo.java:12)"),
    rec("game-1", "\tat labyrinth.server.Foo.baz(Foo.java:34)"),
    rec("game-1", "\t... 5 more"),
    rec("game-1", "Caused by: java.lang.RuntimeException: inner"),
    rec("game-1", "\tat labyrinth.server.Inner.run(Inner.java:56)"),
    rec("game-1", f"2026-11-29T10:00:02.000Z  INFO 1 --- [main] fixture [ip001] : client {ip} connected"),
    rec("game-1", f'2026-11-29T10:00:02.000Z  INFO 1 --- [main] fixture [tk001] : body {{"identifierToken":"{token}","x":1}}'),
    rec("game-1", f"2026-11-29T10:00:02.000Z  INFO 1 --- [main] fixture [pl001] : PLAYER: {name} joined"),
]
open(dest, "w").write("\n".join(lines) + "\n")
flood = [rec("game-9", f"2026-11-29T10:00:03.000Z  INFO 1 --- [main] fixture : flood {i}") for i in range(500)]
open(dest.replace("abc123-json", "def456-json"), "w").write("\n".join(flood) + "\n")
PY
mkdir -p "$WORK/containers/def456"
mv "$dir/def456-json.log" "$WORK/flood.log"

# --- Loki and Alloy -------------------------------------------------------------
cat >"$WORK/loki.yml" <<'YML'
auth_enabled: false
server: {http_listen_port: 3100}
common:
  instance_addr: 127.0.0.1
  path_prefix: /tmp/loki
  storage: {filesystem: {chunks_directory: /tmp/loki/chunks, rules_directory: /tmp/loki/rules}}
  replication_factor: 1
  ring: {kvstore: {store: inmemory}}
schema_config:
  configs:
    - {from: "2024-01-01", store: tsdb, object_store: filesystem, schema: v13, index: {prefix: index_, period: 24h}}
limits_config: {allow_structured_metadata: true}
YML
docker network create "$P-net" >/dev/null
docker run -d --name "$P-loki" --network "$P-net" -p 127.0.0.1::3100 \
  --user 10001 --read-only --tmpfs /tmp/loki:uid=10001 --cap-drop ALL --security-opt no-new-privileges \
  -v "$WORK/loki.yml:/etc/loki/loki.yml:ro" "$LOKI_IMAGE" -config.file=/etc/loki/loki.yml >/dev/null
LOKI_PORT=$(docker port "$P-loki" 3100/tcp | head -1 | sed 's/.*://')
LOKI=http://127.0.0.1:$LOKI_PORT
end=$((SECONDS + 60))
until curl -fs "$LOKI/ready" >/dev/null 2>&1; do
  [ $SECONDS -lt $end ] || { echo "Loki not ready" >&2; docker logs "$P-loki" 2>&1 | tail -20 >&2; exit 1; }
  sleep 1
done

[ -f "$CONFIG" ] || { echo "no Alloy config: $CONFIG" >&2; exit 1; }
chmod -R a+rX "$WORK/containers"
docker run -d --name "$P-alloy" --network "$P-net" --user 0:0 \
  --read-only --tmpfs /tmp --tmpfs /var/lib/alloy --cap-drop ALL --security-opt no-new-privileges \
  -e LOKI_URL="http://$P-loki:3100/loki/api/v1/push" -e ALLOY_ENV=test -e ALLOY_VM=s2t \
  -v "$CONFIG:/etc/alloy/config.alloy:ro" -v "$WORK/containers:/var/lib/docker/containers:ro" \
  "$ALLOY_IMAGE" run --storage.path=/var/lib/alloy/data --server.http.listen-addr=127.0.0.1:12345 \
  /etc/alloy/config.alloy >/dev/null
sleep 3
if [ "$(docker inspect -f '{{.State.Running}}' "$P-alloy")" != true ]; then
  echo "Alloy did not start:" >&2
  docker logs "$P-alloy" 2>&1 | tail -20 >&2
  exit 1
fi

# the flood: 500 lines appended at once, so Alloy sees them within about a second
cp "$WORK/flood.log" "$WORK/containers/def456/def456-json.log"
chmod a+r "$WORK/containers/def456/def456-json.log"

# --- wait for the stream, query -------------------------------------------------
# query <logql>: all stored lines, one per row.
query() {
  curl -fsG "$LOKI/loki/api/v1/query_range" --data-urlencode "query=$1" --data-urlencode limit=5000 \
    --data-urlencode "start=$(( $(date +%s) - 600 ))000000000" --data-urlencode "end=$(( $(date +%s) + 60 ))000000000" \
    | python3 -c 'import json,sys
for s in json.load(sys.stdin)["data"]["result"]:
    for _, l in s["values"]: print(l)'
}
end=$((SECONDS + 40))
while :; do
  got=$(query '{container="game-1"}' | wc -l)
  # frames (4 lines) are dropped, the exception header and 'Caused by' stay or go
  [ "$got" -ge $((N + 6)) ] && break
  [ $SECONDS -lt $end ] || break
  sleep 1
done
# the flood file is found at the next discovery round (10 s); wait until it is read
end=$((SECONDS + 40))
while [ "$(query '{container="game-9"}' | wc -l)" -eq 0 ] && [ $SECONDS -lt $end ]; do sleep 1; done
sleep 4
query '{container="game-1"}' >"$WORK/stored.txt"
query '{container="game-9"}' >"$WORK/flood.txt"
echo "stored: $(wc -l <"$WORK/stored.txt") lines of container game-1, $(wc -l <"$WORK/flood.txt") of the flood (500 sent)"
fail=0
bad() { echo "FAIL: $*" >&2; fail=1; }

missing=0
for i in $(seq 0 $((N - 1))); do
  grep -q "$(printf '\\[fx%03d\\]' "$i")" "$WORK/stored.txt" || { missing=$((missing + 1)); echo "missing fixture $i: $(sed -n "$((i + 1))p" "$WORK/statements.txt")" >&2; }
done
[ "$missing" -eq 0 ] || bad "$missing fixture lines never arrived"
for m in tr001 ip001 tk001 pl001; do grep -q "\[$m\]" "$WORK/stored.txt" || bad "fixture $m never arrived"; done

leaks=$(grep -c "$NAME" "$WORK/stored.txt" || true)
if [ "$leaks" -ne 0 ]; then
  bad "$leaks stored lines still contain the name:"
  grep "$NAME" "$WORK/stored.txt" | sed 's/^/    /' >&2
fi
grep -q "$IP" "$WORK/stored.txt" && bad "NetBird address stored"
grep -q '10\.98\.x\.x' "$WORK/stored.txt" || bad "address not replaced by 10.98.x.x"
grep -q "$TOKEN" "$WORK/stored.txt" && bad "identifierToken value stored"
grep -qE '^\s+at |^\s+\.\.\. [0-9]+ more|^Caused by:' "$WORK/stored.txt" && bad "stack frames stored"
grep -q 'IllegalStateException: boom' "$WORK/stored.txt" || bad "exception header was dropped too"

flood=$(wc -l <"$WORK/flood.txt")
echo "rate limit: $flood of 500 stored (limit 50/s, burst 100, ceiling 150)"
[ "$flood" -le 150 ] || bad "flood not limited: $flood > 150"
[ "$flood" -ge 50 ] || bad "flood over-limited: $flood < 50"

lbl=$(curl -fs "$LOKI/loki/api/v1/labels" | python3 -c 'import json,sys; print(" ".join(sorted(json.load(sys.stdin)["data"])))')
case $lbl in *container*env*vm*|*container*vm*) ;; *) bad "labels env/vm/container missing: $lbl" ;; esac
[ -z "${KEEP_STORED:-}" ] || cp "$WORK/stored.txt" "$KEEP_STORED"
exit "$fail"
