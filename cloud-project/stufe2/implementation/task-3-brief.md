### Task 3: Fake lobby (D15)

**Files:** Create `tools/fake-lobby/fake_lobby.py`, `tools/fake-lobby/test_fake_lobby.py`, `tools/fake-lobby/README.md`

**Interfaces:**
- **CLI:** `fake_lobby.py --port 8080 --ttl 10 [--allow-inject] [--hang]`.
  Standard-library HTTP server, same JSON field names as `management-api.yml`:
  - `id` is a random UUID string;
  - `lastSeen` is ISO-8601 with offset (`2026-12-01T10:00:00Z`), because the
    generated client parses both;
  - no extra fields.

  `--hang` accepts connections and never answers (for F-04b).
- **Endpoints:**

  | Method and path | Behaviour |
  |---|---|
  | `GET /servers` | list of `GameServer` (`id`, `name`, `uri`, `maxPlayers`, `currentPlayerCount`, `status`, `lastSeen`) |
  | `POST /servers` | `GameServerRegistration` → 201 + `GameServer` |
  | `PUT /servers/{id}` | `GameServerUpdate` → 200, or 404 |
  | `DELETE /servers/{id}` | 204, or 404 |
  | `POST /_inject` | list of raw entries (only with `--allow-inject`) |

- **Expiry:** entries expire after `ttl` seconds without a `PUT`.
- **Used by:** Tasks 4, 6, 10 and CI.

- [ ] **Step 1: Tests:**
  - `test_register_then_listed`
  - `test_heartbeat_updates_status_and_players`
  - `test_entry_expires_after_ttl`
  - `test_delete_unknown_is_404`
  - `test_inject_requires_flag`
  - `test_injected_entries_listed_verbatim`
  - `test_post_returns_201_with_uuid_and_last_seen`
  - `test_hang_mode_never_answers` (client timeout 1 s)
- [ ] **Step 2–4:** fail → implement → pass (`python3 -m unittest discover tools`).
- [ ] **Step 5: Verify** that the real server registers: `java -jar … --management.api.url=http://localhost:8080`, then `curl localhost:8080/servers` lists it with `status`.
- [ ] **Step 6: Commit** `"Fake lobby for local and CI tests"`

