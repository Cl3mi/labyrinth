# Task 6 – Bericht: App-Stack, Game-Container hinter Traefik

**Status:** DONE_WITH_CONCERNS · **Commit:** `74366a9` auf `stufe2` („App stack: game containers behind Traefik with per-IP limits“)

## 1. Umgesetzt (Dateien)

| Datei | Inhalt |
|---|---|
| `deploy/app/compose.yml` | Traefik v3.7.20 (Tag + Digest, `network_mode: host`, uid 65534, read-only, cap_drop ALL, no-new-privileges, 128m) + `game-1..10` (YAML-Anker; App-Werte, Limits 300m/0.5 CPU/pids 256, Healthcheck 5s/2s/60s/1s/3, `stop_grace_period 30s`, json-file-Logging, `restart: unless-stopped`, keine `ports`, feste IP `172.30.82.(10+N)` im Netz `labyrinth`). Traefik-Static-Config als `TRAEFIK_*`-Env: Entry Points `game1..10` auf `:${GAME_PORT_N}` mit `readTimeout 10s`, Metrics auf `${VM_IP}:8899`, API/Ping auf `127.0.0.1:8088`, JSON-Access-Log ohne ClientHost/ClientAddr/ClientPort und ohne Header. |
| `deploy/app/traefik/dynamic.yml` | File-Provider, Go-Template über `INSTANCE_COUNT`/`GAME_PORT_N`: Middlewares `per-ip` (inFlightReq 5) und `handshake-rate` (rateLimit 5/s, Burst 10), beide `ipStrategy.depth 0`; Router `game-N` (`PathPrefix(/game)`, Entry Point `gameN`, beide Middlewares) → `http://172.30.82.(10+N):GAME_PORT_N`. |
| `deploy/envs/{local,staging,prod}.json` | Werte laut Brief (base_port 9082/9182/9082, instance_count 2/1/10, db_host, Präfixe), dazu `management_api_url` und `backup_env`. `public_ip` für staging/prod ist der Platzhalter `s2-ip-unset` (tofu-Output kommt später). |
| `deploy/scripts/render_env.py` + Test | `render_env(env, role, digest, values, secrets)`, Rollen app/db/ops, einfache Anführungszeichen (`$`/Leerzeichen literal), `'`/Zeilenumbruch → ValueError, fehlendes Secret → KeyError mit Namen, Digest muss `sha256:<64 hex>` sein. CLI liest die Secrets aus der Umgebung. |
| `tests/security/compose_audit.py` + Test | Merged die Dateien wie Compose (inkl. `!reset`/`!override`, Anker), prüft pro Service: cap_drop [ALL], no-new-privileges, nicht privileged, Memory-Limit, kein Docker-Socket (außer cadvisor ro), Ports nur `127.0.0.1:`, `network_mode: host` nur für die Allowlist. |
| `deploy/local/compose.override.yml` | Traefik auf dem Bridge-Netz (`network_mode: !reset`), Game-Ports, 8088 und 8899 auf 127.0.0.1; Fake-Lobby (`--allow-inject`) auf 127.0.0.1:8080; alle 10 Games → `MANAGEMENT_API_URL=http://fake-lobby:8080`, INFO-Logging, H2 in-memory (Flyway mit eigener Verbindung); game-3..10 nur mit Profil `more`. |
| `deploy/local/compose.lan.yml` | Opt-in mit `LAN_IP` (Pflichtvariable): Game-Ports 1/2 und Fake-Lobby zusätzlich auf der LAN-IP, `SERVER_PUBLICHOST=$LAN_IP`. Der Audit meldet diese Datei absichtlich (Test dafür vorhanden). |
| `deploy/local/README.md` | Start/Stop, LAN-Opt-in, Hinweise (geteiltes Per-IP-Limit lokal, feste Subnetz-Adresse, Ports). |
| `tests/levels/stack.sh` | Level `stack`, Compose-Projekt `s2t-stack` (über das vorhandene Präfix `s2t-` im Collector abgedeckt). |
| `tests/debug/collect.sh` | Fake-Lobby des Stacks (`s2t-*-lobby-N`) und Traefik-API (Router, Services, Middlewares, Entry Points). |
| `loadtest/smoke/idle_client.py`, `loadtest/smoke/conn_probe.py` | **Nicht in der Dateiliste des Briefs.** Idle-Client für F-09, Verbindungs-Probe für S-19 und den Limit-Check; beide nutzen den WebSocket-Client aus `protocol_smoke.py`. Sie sind committet, damit die Evidence reproduzierbar ist. |
| CHANGELOG, `evidence/INDEX.md`, `2026-11-29_F-09.txt`, `2026-11-29_S-19.txt`, `2026-11-29_ST-00.txt` (Abschnitt angehängt) | INDEX-Einträge F-09, S-19 und der ST-00-Zusatz wurden **vor** den Läufen geschrieben, die Ergebnis-Zeilen danach. |

### Abweichungen vom Brief (bitte bestätigen)
1. **File-Provider statt Docker-Provider/Labels.** Der Docker-Provider braucht den Docker-Socket. Die Security-Baseline und die Audit-Regel des Briefs selbst erlauben den Socket nur für cAdvisor (ro), so widerspricht sich der Brief. Ich habe die Baseline eingehalten: Traefik hat keinen Socket, die Routen kommen aus einem Template auf feste Container-IPs. Folgen:
   - Ein gestoppter oder startender Game-Container liefert 502 statt „kein Router“. Das stört weder ST-00 (gemessen wird bis zum erfolgreichen Handshake) noch den Autoscaler (er nutzt `traefik_open_connections` und `docker compose ps`).
   - Das feste Subnetz `172.30.82.0/24` kann mit einem anderen Docker-Netz kollidieren. Docker bricht dann mit einem klaren Fehler ab.
   - Rückweg falls gewünscht: Labels plus Socket `:ro` für Traefik, Traefik in die Audit-Ausnahme aufnehmen.
2. **Kein `deploy/app/traefik/traefik.yml`.** Getestet mit v3.7.20: Traefik liest genau eine statische Quelle. Bei Datei + Env oder Datei + Flags wird die zweite Quelle ignoriert. Die Ports unterscheiden sich je Umgebung, deshalb liegt die Static-Config als `TRAEFIK_*`-Env in `compose.yml` (Compose interpoliert; das Override überschreibt einzelne Keys).
3. Zwei zusätzliche Helfer-Skripte (siehe Tabelle).

## 2. RED/GREEN
- **RED (mit leeren Stubs):** `test_render_env` 20 Tests, davon 10 failures + 9 errors. `test_compose_audit` 24 Tests, davon 16 failures; die 8 übrigen erwarten „keine Probleme“ und waren gegen den Stub trivial grün. Davor schlug der Import fehl (ModuleNotFoundError).
- **GREEN:** 20/20 und 24/24 OK. Sie laufen im Level `unit` automatisch mit (`python-deploy/scripts`, `python-tests/security`).
- **Negativkontrolle der Stack-Checks:** `inFlightReq amount 50` und `ClientHost: keep` eingepflanzt → `stack-per-ip-limit` und `stack-access-log-no-client` FAIL, alle anderen PASS. Danach zurückgesetzt.

## 3. Spike
- **Traefik HTTP-Router proxyen den Game-WebSocket:** ja. `protocol_smoke.py` (Lobby und `--game`) läuft über game1 und game2.
- **F-09: PASS mit beiden Werten.** Default `readTimeout` (1m0s, `idleTimeout` 3m0s) und `10s`: je 2 Spieler 300 s idle in der Lobby (game1) und im laufenden Spiel (game2), danach ein Round-Trip pro Verbindung, alle offen. Kontrolle: ein unvollständiger Handshake wird bei 10s nach genau 10,0 s geschlossen, die Einstellung wirkt also, nur nicht auf upgegradete Verbindungen.
  - **Gewählt: `readTimeout: 10s`.** Er begrenzt Slow-Header-Fluten, ohne Spieler zu trennen.
- **S-19: pro Router, nicht global.**
  - inFlightReq: mit game1 voll (6. Verbindung → 429) nimmt game2 weitere 5 von derselben IP an. Gegenprobe nach Pause, damit der Rate-Bucket wieder voll ist: der 6. auf game1 bleibt 429, das ist also inFlightReq.
  - rateLimit ebenfalls pro Router: 10 Handshakes (Burst) auf game1, dann 429; game2 direkt danach 5/5 angenommen.
  - Konsequenz: eine IP kann in Prod bis zu 5 × 10 = 50 Verbindungen halten, aber nur 5 pro Port. Die Tomcat-Limits bleiben die zweite Grenze.

## 4. ST-00 über Traefik
- **PASS, Median 9,70 s** (9,70 / 10,28 / 9,48) bei cpus 0.5, gemessen von `docker kill` bis `protocol_smoke.py` über Traefik `game1` besteht.
- Negativkontrolle cpus 0.25: 23,77 s (erkannt).
- **Befund:** `docker kill` löst `restart: unless-stopped` **nicht** aus (Docker wertet es als manuellen Stopp; mit einem Wegwerf-Container geprüft). Darum starten die Kill-Läufe den Container direkt nach dem Kill neu (`compose start`). Ein zusätzlicher echter Crash (SIGSEGV an die JVM, Neustart durch die Restart-Policy) brauchte 10,41 s.
- **Marge nur ca. 2 s:** Lokal startet Spring in 7,5–8,8 s statt 4,1 s, weil die App beim Start Flyway auf H2 ausführt. Prod (Flyway aus) sollte schneller sein; Task 7 (Postgres) gleicht lokal an.

## 5. Traefik-Metrik
`traefik_open_connections{entrypoint="gameN",protocol="TCP"}` (Gauge, HELP „How many open connections exist, by entryPoint and protocol“). Andere `protocol`-Werte für die Game-Entry-Points habe ich nicht gesehen. Das passt zu Task 5 (`_SERIES`/`_ENTRYPOINT`-Regex, Summe über protocol). Der Check `stack-open-connections-metric` prüft, dass eine offene Verbindung auf game2 den Wert 1 ergibt.

## 6. Stack-Level
`tests/check.sh stack` (unit + image + stack): **ALL PASSED**, 25 Checks.
- Gesamtzeit 2m00s im ersten und 2m34s im finalen Lauf (`20261129T112106Z`).
- Level `stack` allein: ca. 36 s bzw. 78 s, Budget 8 min. Die Streuung kommt von `stack-game-traefik` (18–59 s, bekannte AI-Push-Schleife des Servers).
- Checks: compose config für alle Envs + Audit, Up/healthy + genau 4 Services + Router `game-1@file game-2@file`, Smoke und `--game` über game1/game2, Fake-Lobby `Team02 Local #1|ws://127.0.0.1:9082|LOBBY` und `#2|…:9083`, Limit+1 → genau eine 429, Metrik, Access-Log ohne Client-Felder.
- Nichts bleibt nach dem Lauf stehen.

## 7. Self-Review und Bedenken
1. **Provider-Entscheidung (Abweichung 1)** ist die wichtigste offene Frage für den Plan.
2. **`public_ip` = `s2-ip-unset`** in staging/prod.json. `render_env` prüft das nicht; vor dem ersten Deploy (Task 16) muss der tofu-Output eingetragen werden, sonst melden sich die Server mit einer unbrauchbaren URI an.
3. **Autoscaler (Task 5)** ruft `docker compose -p app up -d --no-deps game-N` ohne `-f`/`--env-file` auf. Mit dieser Compose-Datei braucht das `COMPOSE_DIR=deploy/app` und eine `.env` dort (oder Anpassung). Sonst fehlen die Pflichtvariablen und der Aufruf schlägt fehl. Für den Deploy-Task festhalten.
4. **Restart-Semantik:** Der Autoscaler bzw. das Healing muss gekillte oder gestoppte Container selbst starten; die Restart-Policy greift nur bei Crashes.
5. Lokal teilen sich alle Clients ein Per-IP-Limit (Bridge-Gateway). Die Stack-Checks laufen deshalb seriell und schließen ihre Verbindungen.
6. `dynamic.yml` enthält Go-Template-Syntax. Ein späterer yamllint-Lauf muss die Datei ausnehmen.
7. Entry Points binden in Prod auf `:PORT` (alle Interfaces); ufw ist laut Design die einzige Firewall. Staging hat Entry Points für 9183–9191 ohne Router (404), ufw blockt sie.
8. Evidence: gescannt auf `10.98.x.x`, keine Treffer; keine Secrets (das lokale DB-Passwort wird zufällig erzeugt und landet nicht in `tests/out`). gitleaks ist noch nicht in `tools.sh` und lief deshalb nicht.

**Werte für Global Constraints:** `readTimeout 10s` (Game-Entry-Points); S-19 = Limits pro Router; Traefik `v3.7.20@sha256:8301d6f6…fe28`; Subnetz `labyrinth` 172.30.82.0/24.

## 8. Manuelle Schritte offen
- **Echter Client (Step 5, ca. 5 min):** `LAN_IP=<Laptop-LAN-IP>` mit `-f deploy/local/compose.lan.yml` starten, im Client die Lobby-URL `http://<LAN-IP>:8080` eintragen → „Team02 Local #1“ ist gelistet → zwei Clients joinen, starten, je ein Zug.

---

# Fix-Runde 1 (Commit `981febf`)

Entscheidungen des Koordinators: File-Provider mit festen IPs und `TRAEFIK_*`-Static-Env sind akzeptiert.

## 1. Port-Lücke im Audit
- `_port_loopback`: Jeder Long-Form-Eintrag braucht jetzt `host_ip == "127.0.0.1"`, auch ohne `published` (Docker publiziert sonst auf 0.0.0.0 mit Zufallsport). Short-Form wie bisher nur `127.0.0.1:`.
- Fixtures: `ports: [{target: 80}]` → genau 1 Problem; `"80"` → genau 1 Problem (das war schon vorher erkannt).

## 2. Feste IPs ohne reservierten Bereich
- `deploy/app/compose.yml`: `ip_range: 172.30.82.128/25` neben `subnet: 172.30.82.0/24`, mit Kommentar. Feste Adressen .2/.3/.11–.20 liegen außerhalb; dynamische Container (DB, Migration ab Task 7) bekommen nur .128–.255. Das Override definiert kein eigenes Netz und erbt.
- Test `RealFiles.test_fixed_addresses_outside_the_dynamic_range`: alle 12 `ipv4_address` der gemergten Dateien liegen im Subnetz und nicht in `ip_range`.
- Am laufenden Stack geprüft: `docker network inspect s2t-stack_labyrinth` → `172.30.82.0/24 range=172.30.82.128/25`, game-1 = 172.30.82.11, traefik = 172.30.82.2. Der Stack kommt hoch (`stack-up-healthy` PASS).

## 3. Weitere Audit-Lücken
- Verzeichnisse, die den Socket enthalten (`/`, `/var`, `/var/run`, `/run`, auch mit `/` am Ende und in Long-Form), zählen als Socket-Mount. Erlaubt nur für cadvisor read-only (`/:/rootfs:ro`, `/var/run:/var/run:ro`, Fixture).
- Fixture für unkritische Mounts (`/var/lib/app`, `./conf`, Named Volume) → keine Probleme.
- `network_mode: service:X` / `container:X` → Problem (Fixture für beide).

## 4. Aufräumen bei Ctrl-C
- `tests/check.sh`: `trap 'on_signal 130' INT`, `trap 'on_signal 143' TERM`. Der Handler läuft so:
  1. Er schreibt die Teil-Ausgabe des unterbrochenen Checks als `=== INTERRUPTED <name>` nach `check.log` und löscht dessen mktemp-Datei.
  2. Collect läuft nur, wenn schon ein Check FAIL war.
  3. Danach Teardown, dann Exit 130 bzw. 143.
- Neu: `CHECK_LEVELS_DIR` ersetzt `tests/levels` (nur für den Selbsttest).
- `stack_teardown`: löscht zuerst `$STACK_ENV_DIR` (DB-Passwort), dann `docker compose -p s2t-stack down -v --remove-orphans` aus `/`. Das geht über das Projekt-Label und funktioniert auch, wenn die Env-Datei nie geschrieben wurde (geprüft: rc 0).
- Selbsttest `tests/lib/test_check.py` (läuft in `unit` als `python-tests/lib`) mit einem Fake-Level, an die Prozessgruppe gesendet:
  - SIGINT → rc 130, Teardown gelaufen, Fake-Secret-Verzeichnis weg, kein `collect/`, TMPDIR leer, `INTERRUPTED` steht im Log;
  - SIGINT nach einem FAIL → `collect/` vorhanden, Teardown gelaufen;
  - SIGTERM → rc 143, Teardown gelaufen.

## RED/GREEN
```
$ python3 -m unittest discover -s tests/security      # neue Fixtures, alter Code
FAIL: test_directory_holding_the_socket
FAIL: test_directory_holding_the_socket_long_syntax
FAIL: test_network_mode_of_another_service_or_container
FAIL: test_port_long_syntax_without_published
ERROR: test_fixed_addresses_outside_the_dynamic_range   (KeyError 'ip_range')
Ran 32 tests  FAILED (failures=4, errors=1)
# nach dem Fix:
Ran 32 tests  OK
$ python3 tests/security/compose_audit.py deploy/app/compose.yml deploy/local/compose.override.yml
OK 12 services in deploy/app/compose.yml + deploy/local/compose.override.yml

$ python3 -m unittest discover -s tests/lib            # mit auskommentierten trap-Zeilen
AssertionError: -2 != 130   (x2)
AssertionError: -15 != 143
Ran 3 tests  FAILED (failures=3)
# mit trap:
Ran 3 tests  OK
```

## Echter Abbruch eines Stack-Laufs
`tests/check.sh stack --only` gestartet, SIGINT an die Prozessgruppe nach `stack-smoke-traefik`:
```
PASS stack-compose-config 1s
PASS stack-up-healthy 12s
PASS stack-smoke-traefik 0s
interrupted
containers left: 0
network left: 0
```
In diesem Lauf blieb noch die mktemp-Ausgabedatei des unterbrochenen Checks in /tmp liegen (Smoke-Ausgabe, kein Secret). Das Env-Verzeichnis war weg. Daraufhin habe ich die `CHECK_TMP`-Behandlung ergänzt, die der Selbsttest jetzt mit prüft (TMPDIR leer).

## Build loop
```
$ time tests/check.sh stack
... (26 Checks, darunter neu python-tests/lib)
PASS stack-compose-config 1s
PASS stack-up-healthy 6s
PASS stack-smoke-traefik 1s
PASS stack-game-traefik 49s
PASS stack-lobby-entries 1s
PASS stack-per-ip-limit 0s
PASS stack-open-connections-metric 3s
PASS stack-access-log-no-client 0s
ALL PASSED (20261129T113450Z)
real 2m31.945s
```
Shellcheck sauber (`SC2034` für `CHECK_TMP`/`CHECK_NAME` mit derselben Disable-Begründung wie bei `TEARDOWN`). Danach laufen keine `s2t-`-Container mehr.

Hinweis: Wegen der `CHECK_TMP`-Ergänzung lief `tests/check.sh stack` zweimal (`20261129T113108Z` vor dieser Ergänzung, `20261129T113450Z` final), beide ALL PASSED.
