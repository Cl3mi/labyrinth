# Task 4: Container image, protocol smoke, start/memory gates (Bericht)

Status: **DONE_WITH_CONCERNS**. Zwei Commits auf `stufe2`:
- `3935f55` Server: update Spring Boot and Tomcat for security fixes
- `a5b5b1e` Container image, protocol smoke test and start/memory gates

## Gewählte Werte
| Wert | Ergebnis | Grund |
|---|---|---|
| `cpus` | **0.5** (vorläufig) | Das niedrigste Limit, das ST-00 besteht: Median 5,44 s mit CDS + C1. Regel aus INDEX.md, vor den Läufen festgelegt. |
| CDS (`/app/app.jsa`) | **ja** | Bei 0.5 CPU + C1 −50 % (10,85 → 5,44 s); bei 1.0 ohne C1 −42 %. |
| C1 (`-XX:TieredStopAtLevel=1`) | **ja** | Start −53 % (CDS, 0.5: 11,57 → 5,44 s). KI-Zug-Compute ist nicht langsamer (Median 2 ms, p90 6 ms gegen 66 ms ohne C1). Der P-00-Teil bleibt offen (Task 11). |
| `-XX:MaxMetaspaceSize` | **16m** | Metaspace nach einem Spiel 10,4 MiB × 1,5, aufgerundet. |
| Heap/Limit | unverändert: `-Xmx192m`, `mem_limit 300m` | Peak 158,8 MiB, M-00 besteht. |

Für die Global Constraints: `JAVA_TOOL_OPTIONS=-Xmx192m -XX:+UseSerialGC -XX:ReservedCodeCacheSize=32m -XX:MaxMetaspaceSize=16m -XX:TieredStopAtLevel=1 -XX:+ExitOnOutOfMemoryError -Dsun.net.client.defaultConnectTimeout=2000 -Dsun.net.client.defaultReadTimeout=3000`, `cpus 0.5`, `mem_limit 300m`, `pids_limit 256`. Der Entrypoint mappt das CDS-Archiv selbst.

## Umgesetzt (Dateien)
- **Image**
  - `Labyrinth.Server/Dockerfile`: Multi-Stage mit `maven:3.9-eclipse-temurin-25@sha256:93b8…` und `eclipse-temurin:25-jre-noble@sha256:f3dd…`. Das Jar ist entpackt (`app.jar` + `lib/`).
  - Uid 10001, HEALTHCHECK über bash `/dev/tcp` (das Image hat weder curl noch wget) mit den Werten aus den Global Constraints.
  - Das CDS-Training läuft im Build mit `MANAGEMENT_API_URL=http://127.0.0.1:9`. Entrypoint: `java -XX:SharedArchiveFile=/app/app.jsa -jar /app/app.jar`.
  - `.dockerignore` lässt nur die drei Maven-Module in den Build-Kontext.
- **Trivy-Ausnahmen:** `.trivyignore.yaml` enthält genau CVE-2026-47884 und CVE-2026-47890 (spring-webmvc), jeweils mit Statement und Ablauf 2027-01-31. `tools.sh` setzt `TRIVY_IGNOREFILE` darauf. Geprüft: Mit der Datei sind die beiden als "Suppressed" gelistet und exit 0, ohne sie (`TRIVY_IGNOREFILE=/dev/null`) 2 CRITICAL und exit 1.
- **Version-Bump (eigener Commit):** Spring Boot 3.5.16, `tomcat.version` 10.1.62, `jackson-bom.version` 2.21.7, `postgresql.version` 42.7.12. Jackson und pgjdbc habe ich gehoben, weil Trivy auf 3.5.16 für sie HIGH mit Fix meldete. Danach 0 HIGH. Server-Tests: 42 Klassen und 575 Testfälle, vor und nach dem Bump identisch. Surefire 3.5.4 und 3.5.6 zählen verschachtelte Klassen im Summenattribut verschieden (156 gegen 565), die Testfälle sind dieselben.
- **`loadtest/smoke/protocol_smoke.py` + `test_protocol_smoke.py`** (37 Tests):
  - Lobby-Szenario: Ein zusätzlicher Spieler sieht am Ende nur sich selbst, damit ist die Lobby nachweislich leer.
  - `--game` nach Ruling A: Die Spieler 2..n schließen den Socket ohne `DISCONNECT`. `TOGGLE_AI` ist nicht nötig, das hat die Probe gezeigt. Ein Kommentar erklärt den Grund.
  - **Neu:** Spieler 1 rotiert die Schub-Reihenfolge pro eigenem Zug. Der erste Zug bleibt Spalte 1 DOWN mit den Fallbacks (siehe Bedenken 2).
- **`tests/lib/container.sh`** (neu, gemeinsam für Level und Gates): Netz, Fake-Lobby, Wegwerf-Postgres und gehärteter Game-Container mit den App values. Flyway bekommt eigene Verbindungsdaten; das ist der Flyway-Fix aus der 2. Rückfrage, akzeptiert.
- **`tests/lib/db_assert.sh`**: `assert_latest_game_running`, `assert_latest_game_finished <iid> <players> [<bots>]` (prüft `is_bot`) und `assert_no_username_column`. Die Checks fragen wiederholt ab, weil der Recorder asynchron schreibt, und nennen Soll und Ist.
- **`tests/levels/image.sh`** (7 Checks): build, hadolint, start-healthy, hardening (uid, read-only, CapDrop, no-new-privileges, Port nur auf 127.0.0.1, Schreibversuch auf `/` scheitert), smoke-lobby mit Fake-Lobby-Eintrag, smoke-game-db, trivy-critical.
- **`tests/check.sh` + `common.sh`:** `TEARDOWN`-Hook, der nach dem Collector läuft. **`collect.sh`:** Fake-Lobby `GET /servers`, DB-Zählungen und die letzten 5 `game`-Zeilen. Snapshots werden nur gezählt.
- **`tests/gates/start_time.sh <cpus> [--runs N] [--c1] [--no-cds]`** und **`tests/gates/memory.sh [--idle S]`**.
- **Doku und Nachweise:** `Labyrinth.Server/DOCKER_DEPLOYMENT.md` neu (Verweis auf Dockerfile und `deploy/`). CHANGELOG mit 6 Zeilen. `evidence/INDEX.md` mit ST-00 und M-00, vor den Läufen geschrieben. Dazu `2026-11-29_ST-00.txt` und `2026-11-29_M-00.txt`.

## Test-Evidence
- **Unit-Tests des Smoke-Clients**
  - RED: ImportError.
  - GREEN: 36 Tests.
  - Für `push_order`: RED (errors=1), dann GREEN mit 37 Tests.
- **Step 2:**
  - hadolint exit 0. Negativkontrolle: eine Datei mit `:latest` und `apt-get install` liefert exit 1.
  - Build: 56 s kalt.
  - Container `healthy`, `id -u` = 10001, Hardening per `docker inspect` bestätigt.
  - Smoke `OK lobby players=2`.
  - Fake-Lobby: `[{"name": "Team02 Local #1", "uri": "ws://localhost:19082", "status": "LOBBY", …}]`.
  - Trivy CRITICAL: exit 0, 2 unterdrückt, 0 HIGH.
- **ST-00, Session 2** (Host direkt nach dem Neustart; Mediane in s):

  | | 1.0 | 0.5 | 0.25 |
  |---|---|---|---|
  | ohne Archiv | 11,50 | 14,61 | – |
  | CDS | 6,72 | 11,57 | 23,93 |
  | AOT-Cache | 6,22 | 21,13 | – |
  | ohne Archiv + C1 | 4,46 | 10,85 | – |
  | **CDS + C1** | 4,43 | **5,44** | 13,85 (Negativkontrolle erkannt) |
  | AOT + C1 | 3,20 | 5,55 | – |

  Session 1 (Host unter Last, nachts): ohne Archiv 1.0 12,97 **FAIL**; CDS 1.0 10,88; alle 0.5-Varianten ohne C1 **FAIL** (24–37 s); AOT 0.25 51,96. Diese Läufe stehen in der Evidence-Datei.
- **C1/KI-Zug** (0.5, CDS):

  | | Compute Median | Compute p90 | Gesamt Median |
  |---|---|---|---|
  | C1 (n=52) | 2 ms | 6 ms | 3009 ms |
  | C2 (n=19) | 2 ms | 66 ms | 3012 ms |

  Der Gesamtwert besteht fast nur aus den festen 2 × 1,5 s Pausen der KI. P-00 (mit und ohne C1) ist offen und kommt in Task 11.
- **M-00:**
  - idle 155,1 MiB, nach dem Spiel 158,8 MiB (VmHWM), cgroup.peak 140,8 MiB.
  - 10 × 158,8 + 600 = 2188 ≤ 3600: **PASS**.
  - Metaspace 10,4 MiB → 16m. Kontrolllauf mit 16m: 156,1 MiB, Spiel OK.
- **Step 4b** (finale Flags, 3 Läufe `--game -v`):
  - `GAME_OVER` nach **6,6 / 36,2 / 6,0 s** (Median 6,6 s).
  - Jeweils `assert_latest_game_running` (während des Spiels), `assert_latest_game_finished local-1 2 1` und `assert_no_username_column` OK.
  - DB danach: 3 FINISHED, 6 Ergebniszeilen, 0 Snapshots.
- **Robustheit:** 15/15 Spiele mit dem korrigierten Client erreichten `GAME_OVER`, das längste nach 69 s.
- **`tests/check.sh image`:** ALL PASSED (20261129T103230Z) in 67 s, davon Level `image` 34 s bei warmem Build-Cache. Kalt rechne ich mit etwa 2–3 min (Build ~1 min, Trivy-DB-Download); das liegt im 5-min-Budget.
- **Negativtest des Levels:** Mit `GAME_JAVA_OPTS=-Xmx1m` gibt es FAIL-Zeilen, der Collector sammelt Zustand, Logs, Lobby und DB, danach räumt der Teardown alles weg (0 Container), und in den gesammelten Dateien steht kein Passwort.

## Trivy-Ausnahme: was ich im Code geprüft habe
- **grep über Server, ManagementClient und Contracts** (`src`, auch `.properties`/`.yml`) nach `Xslt`, `SseEmitter`, `ServerSentEvent`, `text/event-stream`, `FragmentsRendering`, `ModelAndView`, `ViewResolver`, thymeleaf/freemarker/mustache/jsp, `@Controller`/`@RestController`/`@*Mapping`, `ResponseBodyEmitter`, `StreamingResponseBody`, `WebMvcConfigurer`, `spring.mvc`: **0 Treffer**.
- **Ressourcen:** keine `templates/`, keine `static/`.
- **Laufzeit-Classpath** (`/app/lib`): keine Template-, XSLT- oder WebFlux-Jars.
- **Endpunkte:** nur der WebSocket-Handler `/game` und Actuator. Die einzige MVC-View ist die Whitelabel-`/error`-Seite von Spring Boot, ein `StaticView` und kein `XsltView`.

## Bedenken
1. **`cpus 0.5` ist knapp abgesichert.** Unter Last (Session 1) fielen alle 0.5-Läufe ohne C1 durch. 0.5 hängt also an CDS + C1 und sollte mit P-00 (Task 11) und F-01 unter Last bestätigt werden; sonst zurück auf 1.0. Bei 1.0 + C1 bringt CDS nichts mehr (4,43 gegen 4,46 s), dort würde ich es weglassen.
2. **KI-Schleife (Spielcode, unverändert).** Die Server-KI plant oft genau die Umkehr des letzten Schubs, der Server lehnt ab, und die KI schiebt dann zufällig. Bei konstantem "Spalte 1 DOWN" lief 1 von 12 Spielen über 300 s. Gefunden habe ich das im Serverlog einer Reproduktion (`Executing shift: UP at index 1 … Planned shift failed, forcing random`, 31-mal). Abhilfe im Client: Spieler 1 rotiert die Schub-Reihenfolge pro eigenem Zug. Das weicht leicht vom Ruling ab ("keeps playing minimal turns" mit festem Schub); die Züge sind weiterhin minimal und legal. Steht im CHANGELOG.
3. **`MaxMetaspaceSize=16m` hängt am CDS-Archiv.** Ohne Archiv braucht die App 46 MiB Metaspace und würde beim Start mit `OutOfMemoryError` enden. Das Archiv entsteht im selben Image mit derselben JRE, sollte also immer passen. Wer das Image später ohne Archiv betreibt, muss den Wert anheben (z. B. 72m).
4. **AOT-Cache** (JDK 25, `-XX:AOTCacheOutput`) habe ich zusätzlich gemessen. Bei 0.5 ist er nicht besser als CDS, deshalb bleibt es beim CDS-Archiv aus dem Brief.
5. **M-00 mit `mem_limit 300m`:** Das Kriterium (Peak ≤ 300 MiB) ist für jeden Container erfüllt, der nicht per OOM beendet wird. Aussagekräftig ist der Abstand zum Limit: ~140 MiB Reserve.
6. **Session-Wechsel:** Der Host wurde während der Arbeit neu gestartet, und `/tmp` (Scratchpad) war danach leer. Die Entscheidungen beruhen auf Session 2; Session 1 steht vollständig in der Evidence-Datei.
7. **`DOCKER_DEPLOYMENT.md`** verweist auf `deploy/`, das erst in einem späteren Task entsteht.

## Self-Review
- Nur explizite Pfade gestaget.
- Keine Planungsdoku-Namen oder Decision-IDs in Dateien oder Commit-Messages; grep über alle commiteten Dateien ist sauber.
- Keine LAN- oder `10.98.x`-IPs, keine echten Spielernamen (nur `smoke-*`), keine Snapshot-Inhalte, keine Passwörter in Evidence, Collect oder Logs.
- Jeder Container hat `MANAGEMENT_API_URL` auf Fake-Lobby oder `127.0.0.1:9`, auch das CDS-Training im Build.
- Alle `s2t-`-Container und -Netze sind entfernt. Die Mess-Images `dev-aot` und `dev-cds` sind gelöscht; `labyrinth-server:dev` (= finales Image `bc22df4f…`) bleibt.
- shellcheck ist über alle `tests/**/*.sh` sauber.

## Manual steps left
Keine für diesen Task. P-00 mit und ohne C1 folgt automatisiert in Task 11.

---

# Fix-Runde 1 (Commit `074a7e2` "Image: fail fast without the class data archive, safe lobby default")

## 1. `-Xshare:on` + Archiv-Check
- Entrypoint: `["java", "-Xshare:on", "-XX:SharedArchiveFile=/app/app.jsa", "-jar", "/app/app.jar"]`.
- `image_hardening` prüft zusätzlich den Entrypoint und dass das Archiv mappt (`java -Xshare:on -XX:SharedArchiveFile=/app/app.jsa -cp /app/app.jar -version` → `sharing`).
  - Der erste Versuch ohne `-cp` war falsch: Ohne den App-Classpath passt das Archiv nie (`shared class paths mismatch`), und der Check schlug zu Recht fehl.
- CHANGELOG und INDEX: 16m setzt CDS und C1 voraus. Mit CDS und C2 waren es 14,1 MiB; ohne C1 also `memory.sh` neu laufen lassen, das ergäbe etwa 22m.
- Negativkontrolle (nicht committet):
```
$ docker run --rm --read-only --tmpfs /tmp --memory 300m --entrypoint java labyrinth-server:dev -Xshare:on -XX:SharedArchiveFile=/app/missing.jsa -XX:MaxMetaspaceSize=16m -XX:+ExitOnOutOfMemoryError -jar /app/app.jar
[0.001s][error][cds] Not a valid shared archive file (/app/missing.jsa)
[0.001s][error][cds] CDS is incompatible with other specified options.
Error occurred during initialization of VM
Unable to use shared archive: invalid archive
exit 1
# Archiv im Image durch 1 MiB Zufallsdaten ersetzt, Entrypoint unverändert:
[0.003s][error  ][cds] Not a valid shared archive file (/app/app.jsa)
Error occurred during initialization of VM
Unable to use shared archive: invalid archive
exit 1
```
Der Prozess endet sofort mit einem CDS-Fehler. Es gibt keinen OOM-Loop.

## 2. 0.5 CPU vorläufig
- Markiert in `evidence/INDEX.md` und als Kommentar am `GAME_CPUS`-Default in `tests/lib/container.sh`.
- Lauf unter synthetischer Last (4 bash-Busy-Loops auf dem 6-Kern-Host), finales Image `sha256:e3d996c4…`, `tests/gates/start_time.sh 0.5`:
```
run 1: healthy 5.17s, smoke ok 5.42s (spring started in 4.114s)
run 2: healthy 5.48s, smoke ok 5.71s (spring started in 4.096s)
run 3: healthy 5.40s, smoke ok 5.61s (spring started in 4.106s)
median smoke ok: 5.61s over 3 run(s), 0 failed
```
- Steht als Nachtrag in der ST-00-Evidence. Grenze des Laufs: Mit 2 freien Kernen konkurriert das 0.5-Kontingent kaum um CPU. Das ersetzt F-01/P-00 auf einem 2-vCPU-Host mit 10 Containern nicht, 0.5 bleibt also vorläufig.

## 3. Trivy-Statement korrigiert
`.trivyignore.yaml` und die CHANGELOG-Zeile sagen jetzt: keine Controller oder Views der Anwendung; der einzige MVC-Handler ist der eingebaute Error-Controller von Spring Boot mit einer statischen View; kein XsltView und keine XSLT- oder Template-Engine; kein SSE. Trivy liest die Datei weiterhin: Im Level `image-trivy-critical` PASS, 2 unterdrückt.

## 4. Sicherer Lobby-Default
- Laufzeit-Stage: `ENV MANAGEMENT_API_URL=http://127.0.0.1:9`. `docker run --rm --entrypoint sh labyrinth-server:dev -c 'echo $MANAGEMENT_API_URL'` → `http://127.0.0.1:9`.
- In DOCKER_DEPLOYMENT.md dokumentiert, ebenso `-Xshare:on` und die Kopplung des Metaspace-Werts.

## Abdeckende Checks
- `hadolint Labyrinth.Server/Dockerfile`: sauber.
- `tests/check.sh image` → `ALL PASSED (20261129T104321Z)` in 71 s.
  - unit: 6/6 PASS.
  - image: 7/7 PASS, darunter image-hardening mit den neuen CDS- und Entrypoint-Asserts.
- Danach 0 `s2t-`-Container.

## Hinweis
Das Image hat jetzt den Digest `e3d996c4…` (neuer Entrypoint und ENV). ST-00 und M-00 wurden auf `bc22df4f…` gemessen; Klassen und Archiv sind identisch, nur die beiden Image-Metadaten sind neu. Der Lauf unter Last (5,61 s) und der `image`-Level liefen auf dem neuen Image.
