### Task 9: Ops stack – metrics, logs, dashboards, alerts (D11)

**Files:** Create `deploy/ops/compose.yml`, `deploy/ops/prometheus/{prometheus.yml,rules/slo.yml,rules/infra.yml,rules/backup.yml,rules/tests/*.yml}`, `deploy/ops/alertmanager/alertmanager.yml`, `deploy/ops/loki/config.yml`, `deploy/ops/blackbox/blackbox.yml`, `deploy/ops/grafana/{provisioning/**,dashboards/overview.json,dashboards/slo.json}`, `deploy/ops/lobby-exporter/{lobby_exporter.py,test_lobby_exporter.py}`, `deploy/scripts/render_targets.py` + `test_render_targets.py`, `tests/levels/full.sh`. Modify `deploy/local/compose.override.yml` (agents, ops, a local webhook sink instead of ntfy), `tests/levels/unit.sh` (`promtool test rules`), `tests/debug/collect.sh` (Prometheus targets, firing alerts)

**Interfaces:**
- **Services:**
  - Prometheus, Alertmanager, blackbox and lobby-exporter: bridge network, ports
    only on `127.0.0.1`;
  - Loki: host network `:3100`, ufw from `10.1.2.0/24`;
  - Grafana: host network `:3000`, admin from env (`GRAFANA_ADMIN_USER` ≠ `admin`),
    anonymous off, sign-up off, brute-force protection on, dashboards provisioned
    read-only.
- **`render_targets.py`:** reads `deploy/envs/*.json` → file_sd JSON for game
  probes (`<internal_ip>:<port>` with labels `env`, `instance=<prefix>N`) and for
  exporters.
- **blackbox module `ws_handshake`:** `prober: tcp`, `query_response`: send
  `GET /game HTTP/1.1` with `Upgrade: websocket`, `Connection: Upgrade`,
  `Sec-WebSocket-Version: 13`, `Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==`, then
  expect `^HTTP/1.1 101`. Probes go through Traefik (internal address).
- **lobby-exporter:** uses `deploy/lib/lobby.py`; serves `:9300`, polls the lobby
  at most every 15 s. Metrics:
  - `labyrinth_instance_players{env,instance}`
  - `labyrinth_instance_in_lobby{env,instance}`
  - `labyrinth_instance_status{env,instance,status}`
  - `labyrinth_lobby_foreign_entries{env}`
  - `labyrinth_lobby_up`
- **Recording rule `labyrinth:joinable:bool{env}`:** 1 if ≥ 1 instance has
  `in_lobby == 1`, status `LOBBY`, `probe_success == 1` and
  `labyrinth_instance_running == 1`. SLI = `avg_over_time` of it.
- **Alerts** (each with one firing and one silent `promtool` case):

  | Alert | Condition | Severity |
  |---|---|---|
  | `GameInstanceDown` | `probe_success == 0` while `labyrinth_instance_running == 1`, > 1 m | critical |
  | `NoFreeInstance` | prod joinable == 0 for 2 m | critical |
  | `SLOBurnFast` | burn rate > 14.4 over 1 h and 5 m | critical |
  | `SLOBurnSlow` | > 6 over 6 h and 30 m | warning |
  | `BackupTooOld` | > 26 h | warning |
  | `BackupMissing` | metric absent for 26 h | warning |
  | `DiskAlmostFull` | > 80 % | warning |
  | `TargetDown` | 5 m | warning |
  | `ContainerRestarting` | > 3 / 15 m | warning |
  | `ContainerUnhealthy` | `labyrinth_instance_healthy == 0` for 2 m | warning |
  | `LobbySpoofing` | `labyrinth_lobby_foreign_entries > 0` for 5 m | warning |
  | `LogsDropped` | `increase(loki_discarded_samples_total[10m]) > 0` | warning |

- **Loki:** limits per Global Constraints, `retention_period: 168h`, compactor
  retention on.
- **Prometheus:** `--storage.tsdb.retention.time=15d --storage.tsdb.retention.size=6GB`.
- **Alertmanager:** webhook `url_file` = `https://ntfy.sh/<topic>?template=alertmanager`
  (file rendered at deploy time, mode 0600); `group_wait 30s`,
  `group_interval 5m`, `repeat_interval 4h`; text = alert + env + instance only.

- [ ] **Step 1: Tests:**
  - lobby-exporter:
    - `test_foreign_team_ignored`
    - `test_stage1_names_ignored`
    - `test_env_split_by_prefix_and_uri`
    - `test_spoofed_uri_counted_as_foreign`
    - `test_lobby_down_sets_up_0`
    - `test_malformed_json_sets_up_0_no_crash`
  - `render_targets`: prod has 10 probe targets, staging 1.
  - `promtool test rules`: firing and silent per alert.
- [ ] **Step 2–4:** fail → implement → pass; `promtool check config`; `amtool check-config`.
- [ ] **Step 4b: Level `full`.** `tests/levels/full.sh` with the checks from Build loop (targets up, probe 101, test alert at the webhook sink, Loki has this run's logs without test names); `tests/check.sh full` → PASS.
- [ ] **Step 5: Commit** `"Ops stack: metrics, logs, dashboards, burn-rate alerts to ntfy"`

