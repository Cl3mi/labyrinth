# Task 3: Fake lobby (Bericht)

Status: DONE. Commit: siehe `git log -1` auf `stufe2` ("Fake lobby for local and CI tests").

## Umgesetzt
- `tools/fake-lobby/fake_lobby.py`: stdlib-HTTP-Server (ThreadingHTTPServer), CLI `--port --ttl [--host] [--allow-inject] [--hang]`; Endpunkte GET/POST /servers, PUT/DELETE /servers/{id}, POST /_inject. `id` = UUID4, `lastSeen` = ISO-8601 mit `Z`, keine Zusatzfelder. Neue Eintraege starten mit `LOBBY`/0 Spielern. Status-Enum LOBBY|IN_GAME|FINISHED und Pflichtfelder wie in management-api.yml; 400 bei ungueltigem POST/PUT, 404 bei unbekannter ID (JSON `ErrorResponse`). Eintraege laufen nach `ttl` s ohne PUT ab (POST zaehlt als erster Heartbeat). Injizierte Eintraege werden woertlich ausgeliefert und laufen nie ab; ohne `--allow-inject` antwortet `/_inject` mit 404. `--hang` nimmt Verbindungen an und antwortet nie.
- `tools/fake-lobby/test_fake_lobby.py`: 9 Tests (die 8 aus dem Brief + `test_post_invalid_is_400`), echtes HTTP auf ephemerem Port, TTL 1 s fuer den Expiry-Test.
- `tools/fake-lobby/README.md`: Start, Flags, Zweck, ohne Planungsdoku-Verweise.
- API-Datei und Brief widersprechen sich nicht.

## TDD
- RED: `python3 -m unittest discover -s tools/fake-lobby` -> `Ran 1 test ... FAILED (errors=1)` (ImportError, Modul fehlte).
- GREEN: `Ran 9 tests in 4.240s OK` (mit `-W error`, keine ResourceWarnings; poll_interval 0.02 haelt die Suite bei ca. 4 s).

## Schritt 5 (echter Server, Lobby lokal)
Server mit `MANAGEMENT_API_URL=http://localhost:8080` und `--management.api.url=http://localhost:8080`, Lobby `--port 8080 --ttl 10`:
```
$ curl localhost:8080/servers
[{"id": "900f21c6-e3e0-47c8-aa97-85737c3b5bf0", "name": "Team02 Local #1", "uri": "ws://localhost:8082", "maxPlayers": 4, "currentPlayerCount": 0, "status": "LOBBY", "lastSeen": "2026-11-29T00:48:51Z"}]
# 6 s spaeter: lastSeen 00:48:57Z (Heartbeat kommt an, Eintrag bleibt)
# nach Stop des Servers: []   (Deregistrierung per DELETE, Log "Deregistering server")
```
Server und Fake-Lobby danach beendet.

## tests/check.sh unit
`PASS maven-contracts, maven-management-client, maven-server 20s, python-tools/fake-lobby 4s, shellcheck` -> `ALL PASSED (20261129T004907Z)`.

## Self-Review
Diff nur 3 neue Dateien unter `tools/fake-lobby/`, explizit gestaged. Keine Planungsdoku-/Entscheidungs-IDs. Keine Kontakte zur echten Lobby.

## Bedenken
- `--hang` blockiert pro Verbindung einen Thread bis Prozessende (gewollt).
- `POST /_inject` antwortet 201 mit der Liste; `/_inject` ist nicht Teil der echten API.
- Der erste `pkill` im Verifikationsschritt beendete die Shell (Exit 144); keine Prozesse blieben laufen.

## Manual steps left
Keine.

## Fix round 1
Added `__pycache__/` to the root `.gitignore` (next to `**/out/`), removed `tools/fake-lobby/__pycache__/`. `git status --short` showed only the four teammate files (plus the .gitignore change); after `cd tools/fake-lobby && python3 -m unittest test_fake_lobby` (9 tests OK) status was unchanged. Commit 58b4d27 "Ignore Python bytecode caches".
