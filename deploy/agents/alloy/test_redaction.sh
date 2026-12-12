#!/usr/bin/env bash
# test_redaction.sh: the Alloy pipeline (config.alloy) against a throwaway Loki.
# Fixtures are Docker json-file lines in a fake /var/lib/docker/containers:
#   - one line per logging path that passes getUsername() (fixtures.py reads every
#     use under Labyrinth.Server/src/main, so a new statement is covered without
#     touching this file and an unknown use fails the test), filled with a hostile
#     name (spaces, quotes, non-ASCII) and with names that contain the text another
#     message format looks for (`Zq - Wq`, `Zq for player Wq`, ...), each name in its
#     own container (the rate limit is per container);
#   - a stack trace, a NetBird address, an identifierToken, Jackson parse errors that
#     echo client input, a flood of 500 lines.
# Asserts through the Loki API: every fixture line arrived, no word of the name, the
# address or the tokens is stored, stack frames are gone, the flood is cut to the
# configured rate (burst 100 + 50/s), the labels env, vm and container exist.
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
# Hostile on purpose: spaces, quotes, non-ASCII, and the anchor text of the masking
# rules inside the name. Every fixture runs with every name; none of WORDS may be
# stored (a whole line may be over-masked).
NAMES=('Zelda "Link" Ünïcode' 'Zq - Wq' 'Zq for player Wq' 'Zq AI ERROR for Wq'
  'Zq collected treasure Wq' 'Zq has been disconnected Wq' "Zq Assigned 'x' to Wq" 'Zq to move: Wq')
WORDS=(Zelda Link Ünïcode Zq Wq)
# synthetic: inside the VPN range the masking rule targets (10.98.0.0/16), not a real client
IP=10.98.250.250
TOKEN=tok-9f8e7d6c5b4a
UUID=0b9d4c2e-51a7-4f36-8e0d-7a6c1f2b3d45

# shellcheck disable=SC2317,SC2329 # runs from the EXIT trap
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
# Every name use in the server code (fixtures.py); fails on a use that is neither a
# log path nor in username_allowlist.txt. One container (game-1 .. game-8) per name.
mkdir -p "$WORK/fx"
for k in "${!NAMES[@]}"; do
  python3 "$HERE/fixtures.py" "$REPO_ROOT" "${NAMES[$k]}" >"$WORK/fx/$((k + 1)).jsonl"
done
N=$(wc -l <"$WORK/fx/1.jsonl")
[ "$N" -ge 40 ] || { echo "expected at least 40 log paths with a player name, found $N" >&2; exit 1; }
echo "fixtures: $N log lines per name, ${#NAMES[@]} names"
grep -h -o '"level": "[A-Z]*"' "$WORK/fx/1.jsonl" | sort | uniq -c | tr '\n' ' '; echo

python3 - "$WORK" "$IP" "$TOKEN" "$UUID" "${NAMES[@]}" <<'PY'
import json, sys, datetime, os
work, ip, token, uuid, *names = sys.argv[1:]
def ts():
    return datetime.datetime.now(datetime.timezone.utc).strftime("%Y-%m-%dT%H:%M:%S.%f") + "000Z"
def rec(tag, msg):
    return json.dumps({"log": msg + "\n", "stream": "stdout", "time": ts(), "attrs": {"tag": tag}})
for k, name in enumerate(names, 1):
    tag = f"game-{k}"
    lines = []
    def logline(level, mark, msg):
        # Spring Boot's console pattern: date, level, pid, ---, [app] [thread], logger, " : ", message
        lines.append(rec(tag, f"2026-11-29T10:00:00.000Z {level:>5} 1 --- [labyrinth] [  nio-8080-exec-1] fixture.{mark:<30} : {msg}"))
    fx = [json.loads(l) for l in open(f"{work}/fx/{k}.jsonl")]
    for i, f in enumerate(fx):
        if f["raw"]:
            lines.append(rec(tag, f["msg"]))   # exception header: first line of a stack trace
        else:
            logline(f["level"], f"fx{i:03d}", f["msg"])
    logline("ERROR", "tr001", "request failed")
    lines += [rec(tag, "java.lang.IllegalStateException: boom"),
              rec(tag, "\tat labyrinth.server.Foo.bar(Foo.java:12)"),
              rec(tag, "\tat labyrinth.server.Foo.baz(Foo.java:34)"),
              rec(tag, "\t... 5 more"),
              rec(tag, "Caused by: java.lang.RuntimeException: inner"),
              rec(tag, "\tat labyrinth.server.Inner.run(Inner.java:56)")]
    logline("INFO", "ip001", f"client {ip} connected")
    logline("INFO", "tk001", f'body {{"identifierToken":"{token}","x":1}}')
    logline("WARN", "id001", f"Player with identifier token {uuid} not found. Trying to create a new user with given username")
    # an event's toString embeds Player.toString (EventPublisher: "Failed to publish event async")
    logline("ERROR", "ev001", f"Failed to publish event async: PlayerUpdatedEvent[player=Player{{id='11111111-2222-4333-8444-555555555555', name='{name}', currentTile=null, homeTile=null}}]")
    # Jackson parse errors echo client input (GameWebSocketHandler logs them with the stack trace)
    logline("ERROR", "jk001", "Error handling WebSocket message")
    lines += [rec(tag, f"com.fasterxml.jackson.core.JsonParseException: Unrecognized token '{name}': was expecting (JSON String, Number, Array, Object or token 'null', 'true' or 'false')"),
              rec(tag, f' at [Source: (String)"{name}"; line: 1, column: 6]')]
    logline("ERROR", "jk002", "Error handling WebSocket message")
    lines += [rec(tag, f'com.fasterxml.jackson.databind.exc.InvalidFormatException: Cannot deserialize value of type `java.lang.Integer` from String "{name}": not a valid `java.lang.Integer` value'),
              rec(tag, f"com.fasterxml.jackson.core.JsonParseException: Unexpected character ('{name}' (code 90)): expected a valid value")]
    d = f"{work}/containers/abc{k:03d}"
    os.makedirs(d)
    open(f"{d}/abc{k:03d}-json.log", "w").write("\n".join(lines) + "\n")
flood = [rec("game-9", f"2026-11-29T10:00:03.000Z  INFO 1 --- [labyrinth] [main] fixture : flood {i}") for i in range(500)]
open(f"{work}/flood.log", "w").write("\n".join(flood) + "\n")
PY
mkdir -p "$WORK/containers/def456"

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
# every container has at least its N fixture lines, plus the static ones
end=$((SECONDS + 60))
while :; do
  got=$(query '{container=~"game-[1-8]"}' | wc -l)
  [ "$got" -ge $(( (N + 6) * ${#NAMES[@]} )) ] && break
  [ $SECONDS -lt $end ] || break
  sleep 1
done
# the flood file is found at the next discovery round (10 s); wait until it is read
end=$((SECONDS + 40))
while [ "$(query '{container="game-9"}' | wc -l)" -eq 0 ] && [ $SECONDS -lt $end ]; do sleep 1; done
sleep 4
query '{container=~"game-[1-8]"}' >"$WORK/stored.txt"
query '{container="game-9"}' >"$WORK/flood.txt"
echo "stored: $(wc -l <"$WORK/stored.txt") lines of ${#NAMES[@]} name containers, $(wc -l <"$WORK/flood.txt") of the flood (500 sent)"
fail=0
bad() { echo "FAIL: $*" >&2; fail=1; }

missing=0
for k in "${!NAMES[@]}"; do
  query "{container=\"game-$((k + 1))\"}" >"$WORK/stored-$((k + 1)).txt"
  for i in $(seq 0 $((N - 1))); do
    # raw lines (exception headers) carry no marker: they are checked by the leak test only
    [ "$(python3 -c 'import json,sys; print(json.loads(open(sys.argv[1]).read().splitlines()[int(sys.argv[2])])["raw"])' "$WORK/fx/$((k + 1)).jsonl" "$i")" = False ] || continue
    grep -q "fixture\.$(printf 'fx%03d' "$i") " "$WORK/stored-$((k + 1)).txt" \
      || { missing=$((missing + 1)); echo "missing fixture $i of name $((k + 1)): $(sed -n "$((i + 1))p" "$WORK/fx/$((k + 1)).jsonl")" >&2; }
  done
  for m in tr001 ip001 tk001 id001 ev001 jk001 jk002; do
    grep -q "fixture\.$m " "$WORK/stored-$((k + 1)).txt" || bad "fixture $m of name $((k + 1)) never arrived"
  done
done
[ "$missing" -eq 0 ] || bad "$missing fixture lines never arrived"

for word in "${WORDS[@]}"; do
  if grep -qF -- "$word" "$WORK/stored.txt"; then
    bad "stored lines still contain '$word':"
    grep -F -- "$word" "$WORK/stored.txt" | sed 's/^/    /' | head -20 >&2
  fi
done
grep -q "$UUID" "$WORK/stored.txt" && bad "identifier token (uuid) stored"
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
for l in env vm container; do
  case " $lbl " in *" $l "*) ;; *) bad "label $l missing (have: $lbl)" ;; esac
done
[ -z "${KEEP_STORED:-}" ] || cp "$WORK/stored.txt" "$KEEP_STORED"
exit "$fail"
