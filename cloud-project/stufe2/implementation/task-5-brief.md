### Task 5: Lobby library and container autoscaler (D7, D13)

**Files:** Create `deploy/lib/lobby.py`, `deploy/lib/test_lobby.py`, `deploy/app/autoscaler/autoscaler.py`, `deploy/app/autoscaler/test_autoscaler.py`, `deploy/app/autoscaler/labyrinth-autoscaler.{service,timer}`

**Interfaces:**
- **`lobby.py`** (pure, shared by autoscaler, rollout and lobby-exporter):
  - `LobbyEntry(name: str, uri: str, status: str, players: int)` and
    `LobbyView(status: str | None, players: int, matches: int)`.
  - `parse_servers(raw: bytes) -> list[LobbyEntry] | None` returns `None` on
    malformed JSON.
  - `view(entries, name_prefix: str, public_host: str, base_port: int, count: int) -> dict[int, LobbyView]`.
    Instance N matches only `name == f"{name_prefix}{N}"` **and**
    `uri == f"ws://{public_host}:{base_port + N - 1}"`. With several matches the
    busiest wins: most players first, then `IN_GAME` > `FINISHED` > `LOBBY`.
  - `foreign_entries(...) -> int` counts entries with our name pattern and a
    foreign URI.
- **`autoscaler.py`:**
  - `Instance(n: int, running: bool, health: str | None, lobby: LobbyView | None, open_conns: int | None)`.
    `open_conns=None` means unknown, which is treated as busy.
  - `Config(min_free=2, min_running=2, max_instances=10, idle_before_stop=300, unhealthy_before_restart=60)`
    and `Actions(start: list[int], stop: list[int], restart: list[int])`.
  - `decide(instances, lobby_ok: bool, idle_since: dict[int, float], unhealthy_since: dict[int, float], now: float, cfg: Config) -> Actions`
    is pure.
  - "Free" = running, `open_conns == 0` and (no lobby view yet, or
    `LOBBY`/0 players).
  - Start/stop only if `lobby_ok`; restarting unhealthy containers is a local
    signal and also happens without the lobby.
- **`main()`:**
  - inputs: the lobby (`https://mgmt.dvl.spalx.dev/servers`, timeout 5 s);
    `docker compose -p app ps --all --format json` (running and health); Traefik
    `http://<vm-ip>:8899/metrics` (`traefik_open_connections{entrypoint="gameN"}`,
    summed over protocols);
  - actions: start = `docker compose -p app up -d --no-deps game-N`, stop =
    `… stop game-N`, restart = `… restart game-N`;
  - state: idle and unhealthy timestamps in `/run/labyrinth-autoscaler/`;
  - exports `labyrinth_instance_running{env,instance}` and
    `labyrinth_instance_healthy{env,instance}` to
    `/var/lib/node_exporter/textfile/autoscaler.prom` (atomic rename);
  - does nothing if `AUTOSCALER_PAUSE_FILE` exists;
  - runs as a systemd timer on the host.

- [ ] **Step 1: Tests:**
  - `lobby`:
    - `test_match_requires_name_and_uri`
    - `test_busiest_of_duplicates_wins`
    - `test_stage1_names_ignored` (`Team02 Cloud / Autoscale #1`)
    - `test_malformed_json_is_none`
    - `test_foreign_entry_counted`
  - `autoscaler`:
    - `test_starts_missing_free_lowest_first`
    - `test_running_not_yet_in_lobby_counts_as_free`
    - `test_stops_surplus_idle_highest_first_after_300s`
    - `test_never_stops_below_min_running`
    - `test_never_stops_with_open_connections` (lobby says `LOBBY`/0, `open_conns=1`)
    - `test_unknown_open_connections_never_stopped`
    - `test_spoofed_idle_entry_does_not_stop_busy_instance`
    - `test_respects_max`
    - `test_lobby_unreachable_no_start_stop_but_heals`
    - `test_restarts_unhealthy_after_60s`
    - `test_pause_file_does_nothing`
    - `test_min_values_capped_by_max` (staging 1/1/1 never asks for a second
      instance)
    - `test_parse_compose_ps_ndjson_and_array` (Compose ≥ 2.21 prints one JSON
      object per line, older versions an array)
- [ ] **Step 2–4:** fail → implement → pass (`python3 -m unittest discover deploy`).
- [ ] **Step 5: Commit** `"Autoscaler for containers: lobby treated as untrusted, local connection signal, healing"`. After Task 14, diff against the Stage 1 script; differences go into CHANGELOG.

