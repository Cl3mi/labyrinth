# Task 8 report: agents on every VM

Status: DONE (with concerns below). Commit: see `git log -1` on stufe2 ("Monitoring agents with log redaction and rate limits").

## Implemented / files
- deploy/agents/compose.yml: node-exporter (host net, pid host, ro rootfs, `--web.listen-address=${VM_IP}:9100`, textfile dir), cadvisor (host net, `--listen_ip=${VM_IP}`, :8080, socket ro), alloy (bridge net, no ports, reads /var/lib/docker/containers ro, named volume for positions). All images tag+digest. Services are started by name per VM (cadvisor: app-prod/ops; alloy: not staging).
- deploy/agents/alloy/config.alloy: json-file parse (container label from attrs.tag, env/vm labels from ALLOY_ENV/ALLOY_VM, LOKI_URL), trailing newline stripped, drop frames, mask names/token/IP, stage.limit 50/100 per container with drop.
- deploy/agents/alloy/test_redaction.sh: fixtures from `grep -rn 'log\..*getUsername'` at test time (32 today; parser maps each `{}` to its argument, getUsername() -> Zelda), plus stack trace, NetBird IP, identifierToken, "PLAYER: Zelda", 500-line flood. Throwaway Loki (s2t-red-loki) + Alloy (s2t-red-alloy) on s2t-red-net; everything removed on exit/INT/TERM. `ALLOY_CONFIG` overrides the pipeline (for controls).
- tests/levels/stack.sh: checks `stack-agents` (compose audit + config + node-exporter on 127.0.0.1:9100, `node_load1` served; textfile dir is a temp dir via override) and `stack-log-redaction`; teardown extended.
- tests/lib/tools.sh: LOKI_IMAGE pin. Alloy/node-exporter/cadvisor pins live in the compose file (the test reads the Alloy image from there).

## RED / GREEN
- RED 1: no config.alloy -> test fails "no Alloy config" (and before compose.yml existed: cannot find Alloy image).
- RED 2 (real): with only the brief's regexes, 4 of 32 name-bearing lines leak:
  `=== AI START: Zelda ===`, `=== AI END: Zelda ===` (the AI rule masks "START:"/"END:" instead of the name),
  `[TREASURE DEBUG] Assigned '..' to Zelda`, `[TREASURE DEBUG] Zelda has N treasures`.
  Added rules (extras beyond the brief): `AI( ERROR for| START:| END:)?\s+(\S+)`, `Assigned '[^']*' to\s+(\S+)`, `\[TREASURE DEBUG\]\s+(\S+)\s+has\s+\d+ treasures`.
- GREEN: all 32 fixtures arrive (37 stored lines of game-1), 0 contain Zelda; `10.98.4.17` -> `10.98.x.x`; identifierToken value -> `***`; `PLAYER: Zelda` -> `PLAYER: ***`; frames (`at`, `... N more`, `Caused by:`) gone, exception header kept; labels container/env/vm present.
- Negative control (run once, not committed; same lines, all masking stages removed): FAIL, 33 stored lines contain Zelda, NetBird address stored, token stored, address not replaced.
- Rate limit: 500 lines in 1 s -> 104, 101, 104 stored in runs (ceiling asserted 150, floor 50).
- node-exporter locally: `curl 127.0.0.1:9100/metrics | grep node_load1` -> `node_load1 1.25`. cAdvisor tried once with VM_IP=127.0.0.1: serves 1838 container_* series under cap_drop ALL (logs: permission denied on a few files in other containers' overlay dirs).
- compose_audit.py: OK 3 services. shellcheck (unit) clean.
- `tests/check.sh stack`: PASS, 5m19s wall (agents 1s, redaction ~65s).

## Concerns
- Mask regexes only take the next token (`\S+`): a name with a space leaks its second word. Fixtures use `Zelda` only. Server code that logs names in new shapes (not after `player`/`AI`/`Moving`) needs a new rule; the test catches it only if the statement contains getUsername() directly.
- Statements that log a name through another variable (not via getUsername() in the log call) are not covered by the grep.
- node-exporter does not mount host `/` (compose_audit forbids it); only `/srv` is mounted, filesystem collector limited to `^/srv/data$`. Root disk usage is therefore not exported (needs a textfile metric or an audit exception).
- Alloy runs as root (docker log files are root 0640 in a 0710 dir) with cap_drop ALL; cadvisor too.
- Alloy is on the default bridge: reaching Loki at 10.1.2.10:3100 from the bridge needs a ufw rule for the Docker subnet on ops (traffic to the host's own address arrives from 172.x). Alloy on ops itself shows the same.
- ALLOY_ENV / ALLOY_VM are not produced by render_env.py (required variables in compose); the deploy step must set them. LOKI_URL defaults to http://10.1.2.10:3100/loki/api/v1/push.
- The flood limit is per container label; lines are ordered by arrival, so a 1 s burst keeps the first ~100.
- Image versions chosen by me: alloy v1.11.3, loki 3.5.7, node-exporter v1.10.2, cadvisor v0.53.0 (pulled and digests pinned).

## Manual steps left
- Set ALLOY_ENV/ALLOY_VM in the deploy on each VM; create /var/lib/node_exporter/textfile on hosts; ufw rules for 9100/8080 (from ops) and 3100 (from Docker subnet); set Docker daemon `log-opts tag={{.Name}}` on hosts (cloud-init).
- Verify on a real VM that Alloy can read /var/lib/docker/containers as root without capabilities.

# Fix round 1

Commit: see `git log -2` (second Task 8 commit). This report lives under `.superpowers/`, which the pre-commit hook blocks, so it is not committed; the code and CHANGELOG are.

1. GameLogger leaks: `deploy/agents/alloy/fixtures.py` scans every `getUsername()` use under `Labyrinth.Server/src/main` (string-literal/comment-aware statement extraction, balanced-paren argument split, concatenation evaluation, multi-line statements) for `log.<level>(...)`, `gameLogger.log/error(...)` and `beginTurn(...)`. Any other use must be in `deploy/agents/alloy/username_allowlist.txt` (path | statement regex | reason) or the test fails (checked with a fake file: `java/x/A.java:1: String s = "a;{" + p.getUsername();` -> rc 1; the multi-line `log.info` in the same file was classified). Result: 38 fixture lines (was 32): 27 INFO, 3 DEBUG, 3 WARN, 5 ERROR; the new ones are [NEXT_TURN] New Player to move / Starting turn / Resuming turn, [GAME_OVER] Winner / triggered game over, [ACHIEVEMENT].
2. Rules: every `\S+` rule replaced by anchored rules, one per format (list in config.alloy); each checked against the real format string via the fixtures. Hostile name `Zelda "Link" Ünïcode`; the test asserts none of Zelda, Link, Ünïcode occur in Loki. I used greedy captures anchored on the fixed text (end of line or last fixed text), not lazy, where a lazy match could stop inside a name that contains the following text; this over-masks the tail of a few lines (e.g. `for player:? (.+)$` also masks ". Advancing to next player.") which is acceptable. The `[ACHIEVEMENT]`, `Winner:`, `to move:`, `Resuming turn of`, `Assigned`, `[TREASURE DEBUG]`, `Moving`, `Player ... collected/has been/triggered`, `AI START/END`, `AI ERROR for`, `AI ... - ` rules are all exercised. Residual risk (newline in a name; WARN/ERROR statements still emitted in prod) is in CHANGELOG.
3. Root disk: `deploy/agents/rootfs_metrics.sh`, `labyrinth-rootfs-metrics.service/.timer` (60 s, ProtectSystem=strict), `deploy/agents/test_rootfs_metrics.sh` (format, TYPE lines, size = df, atomic: no temp left, failed run leaves file intact; output `node_rootfs_size_bytes=58205257728 node_rootfs_avail_bytes=8012476416`), run inside `stack-agents`. CHANGELOG names the metrics.
4. Alloy network `agents`, subnet `172.30.83.0/24`, in compose.yml and CHANGELOG.
5. Labels env/vm/container asserted separately; `identifier token <uuid>` masked (fixture id001); Jackson fixtures jk001/jk002 (Unrecognized token, Unexpected character, `from String "..."`, plus the ` at [Source: (String)"<name>"` continuation which the frame rule drops) with three new mask rules; stack_teardown doc comment moved back.

## Evidence
- `tests/check.sh stack` -> `ALL PASSED (20261129T163340Z)`, 4m06s; stack-agents 1s, stack-log-redaction 33s. (An earlier run failed `stack-agents` only because my new test compared a file after an intervening successful run; fixed.)
- Negative control (masking stages removed, same fixtures): FAIL: Zelda, Link, Ünïcode, uuid, NetBird address, identifierToken all stored; flood 101 stored.
- Rate limit: 104 of 500 (GREEN run), 101 (control).
- shellcheck: clean on deploy/agents/*.sh, test_redaction.sh, stack.sh.

## Concerns
- Names with a line break remain unmasked in the continuation record (CHANGELOG residual risk).
- Messages whose name reaches a log through a variable not written as `getUsername()` in the statement are not found; the allowlist forces review of every direct use only.
- Exception messages (`ex.getMessage()`) that echo input other than the Jackson forms covered are not masked.

# Fix round 2

1. Anchoring: every message rule is `^<logback prefix><fixed head>(name)<fixed tail>`; the prefix is `^\S+ +[A-Z]+ +\d+ --- (?:\[[^\]]*\] +)+\S+ +: `, matching Spring Boot's console pattern (date, level, pid, `---`, `[app] [thread]`, logger, ` : `). Exception header lines are anchored at `^[\w.$]+: `. Tails are greedy (last occurrence), `Assigned '.*?' to` is lazy. A name can no longer start a rule. Fixtures now run with 8 names (`Zelda "Link" Ünïcode`, `Zq - Wq`, `Zq for player Wq`, `Zq AI ERROR for Wq`, `Zq collected treasure Wq`, `Zq has been disconnected Wq`, `Zq Assigned 'x' to Wq`, `Zq to move: Wq`), each in its own container game-1..8 (rate limit is per container); WORDS Zelda Link Ünïcode Zq Wq must not be stored.
   - RED: the round-1 config against the new test: FAIL for all five words (54+ leaking lines printed, e.g. `Unknown treasure 7 for Zq - Wq`, `Player *** has been disconnected Wq is not on the board`, ev001 event line).
   - Negative control (all masking removed): FAIL for all five words.
   - GREEN: 424 stored lines for 8 names, none contains any word; flood 102 of 500.
2. Record accessor path: `fixtures.py` scans `getUsername()`, `username()` and plain `username` and also `throw new X(msg)` messages; 42 fixture lines per name (was 38). New: exception header lines (`java.lang.IllegalArgumentException: Unknown treasure 7 for <name>` and `... Player <name> is not on the board`, raw, kept by the frame drop) and the `Could not restore game <id>, marking it aborted: <message>` ERROR line; rules for all four. Also found by the wider scan: `Player.toString` (`name='...'`) reaches the log through `EventPublisher` "Failed to publish event async: {event}" (ERROR, written in prod); added fixture ev001 and a rule on `name='(.+)', currentTile=`. The allowlist now has 25 entries (parameters, fields, hand-offs), each with a reason; unknown uses fail the test (checked in round 1 with a fake file).
3. The missing-fixture diagnostic now prints the line from `fx/<k>.jsonl`.

## JdbcGameRecorder:149/231/235 (note)
`ex.getMessage()` from SQL/JSON errors. No stored row has a name column except `game_snapshot.state` (JSONB parameter, valid JSON from Jackson). A Postgres DETAIL echoes row content only for NOT NULL/CHECK violations ("Failing row contains (...)"); game_snapshot's NOT NULL columns are always set by the code, and invalid JSON cannot occur from Jackson, so the snapshot JSON does not reach the message in practice. Not masked; recorded in CHANGELOG as residual risk. Jackson 2.21 shows `REDACTED` for the source in a parse message by default.

## Evidence
`tests/check.sh stack` -> `ALL PASSED (20261129T164832Z)`, 4m35s (stack-agents 1s, stack-log-redaction 42s); shellcheck clean.

## Concerns
- Name accessors other than username (e.g. `getName()` on DTOs) are not scanned; only the allowlist forces review of username uses.
- Greedy tails over-mask lines whose tail text repeats later in the same line; accepted.
- Name containing a line break: unchanged residual risk.
