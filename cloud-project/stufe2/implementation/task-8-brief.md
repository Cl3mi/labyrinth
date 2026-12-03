### Task 8: Agents on every VM (D11, D12)

**Files:** Create `deploy/agents/compose.yml`, `deploy/agents/alloy/config.alloy`, `deploy/agents/alloy/test_redaction.sh`

**Interfaces:**
- **node-exporter** (host network, `pid: host`, rootfs read-only,
  `--web.listen-address=${VM_IP}:9100`, textfile dir
  `/var/lib/node_exporter/textfile`): on every VM.
- **cAdvisor** (host network, `--listen_ip=${VM_IP}`, port 8080, socket read-only):
  app-prod and ops only.
- **Alloy:** app-prod, db-prod, ops; not on staging.
  - reads `/var/lib/docker/containers/*/*-json.log` read-only, takes the container
    name from the `attrs.tag` field (daemon `log-opts tag={{.Name}}`);
  - pushes to `http://10.1.2.10:3100`; labels `env`, `vm`, `container`.
- **Alloy pipeline:**
  1. drop stack-frame lines (`^\s+at `, `^\s+\.\.\. \d+ more`, `^Caused by:`);
  2. mask `(?i)(player:?\s+)\S+`, `(AI( ERROR for)?\s+)\S+`, `(Moving\s+)\S+(\s+to)`
     and `"identifierToken"\s*:\s*"[^"]+"`;
  3. mask `10\.98\.\d+\.\d+` → `10.98.x.x`;
  4. `stage.limit` rate 50 / burst 100 per container, with drop.

- [ ] **Step 1: Test** `test_redaction.sh`: build fixture lines from the code, one line per log statement containing `getUsername()` (`grep -rn 'log\..*getUsername' Labyrinth.Server/src/main`; 29 today), filled with the name `Zelda`. Add a stack trace and a NetBird IP. A new log statement then can't slip through untested. Feed everything through Alloy into a local Loki. Assert via the Loki API: frames dropped, names and IP masked, 500 lines in 1 s → ≤ 150 stored.
- [ ] **Step 2: Verify** `docker compose config`, `compose_audit.py`, and `curl ${VM_IP}:9100/metrics | grep node_load1`.
- [ ] **Step 2b:** Add `test_redaction.sh` to `tests/levels/stack.sh`; `tests/check.sh stack` → PASS.
- [ ] **Step 3: Commit** `"Monitoring agents with log redaction and rate limits"`

