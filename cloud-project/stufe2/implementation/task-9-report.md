# Task 9 – Ops-Stack: Bericht

**Status:** DONE · **Commit:** `71833f3` auf `stufe2` („Ops stack: metrics, logs, dashboards, burn-rate alerts to ntfy“) · **`tests/check.sh full`:** ALL PASSED (`20261129T203017Z`, 7 min 27 s gesamt)

## Umgesetzt (Dateien)

**Neu**
- `deploy/ops/compose.yml`: Prometheus v3.5.0, Alertmanager v0.28.1, blackbox v0.27.0, lobby-exporter (python:3.13-slim) auf der Bridge `ops` (172.30.84.0/24). Prometheus und Alertmanager veröffentlichen nur auf 127.0.0.1, blackbox und lobby-exporter gar nicht. Loki 3.5.7 und Grafana 12.1.1 laufen im Host-Netz. Alle Images mit Tag + Digest, gehärtet (read_only, cap_drop ALL, no-new-privileges, Limits). Die Daten liegen fail-closed unter `/srv/data/{prometheus,prometheus-targets,alertmanager,loki,grafana}`.
  - Alertmanager rendert bei jedem Start `/alertmanager/webhook_url` (umask 077 → 0600) aus `NTFY_TOPIC` als `https://ntfy.sh/<topic>?template=alertmanager`; `url_file` zeigt darauf.
  - Grafana: anonymer Zugang aus, Sign-up aus, Brute-Force-Schutz an, Basic Auth aus, Admin aus der env-Datei, Datenquellen und Dashboards read-only provisioniert.
- `deploy/ops/prometheus/prometheus.yml`: file_sd-Jobs und Retention `15d`/`6GB` (Flags in compose).
  - `node` mit `honor_labels` und Relabel der Autoscaler-Metrik `instance="N"` → `<env>-N`. Das ist nötig, weil die Autoscaler-Metrik nur die Nummer trägt, Probe und lobby-exporter aber `prod-N`.
  - cAdvisor gefiltert auf CPU, Memory, Start-Time und benannte Container.
- `rules/slo.yml`: `labyrinth:joinable:bool`, SLI 5m/30m/1h/6h, Burn-Rates, `NoFreeInstance`, `SLOBurnFast` (1h+5m > 14,4), `SLOBurnSlow` (6h+30m > 6), alle für prod.
- `rules/infra.yml`: `GameInstanceDown`, `DiskAlmostFull` (`node_rootfs_*` und `/srv/data`), `TargetDown`, `ContainerRestarting` (`changes(container_start_time_seconds[15m]) > 3`, instance = Containername), `ContainerUnhealthy`, `LobbySpoofing`, `LogsDropped`.
- `rules/backup.yml`: `BackupTooOld` (> 26 h), `BackupMissing` (`absent` für prod und staging, `for: 26h`).
- `rules/tests/{slo,infra,backup}_test.yml`: je Alert ein feuernder und ein stiller Fall, dazu Joinable-Tests (jede Bedingung einzeln). `exp_labels` sind exakt, ein zusätzliches Label lässt den Test also fehlschlagen.
- `alertmanager/alertmanager.yml`: `group_by [alertname, env, instance]`, 30s/5m/4h. Inhibit: NoFreeInstance unterdrückt die SLOBurn-Alerts derselben env.
- `loki/config.yml`: 1 MB/s (burst 2 MB), 256 KB/s pro Stream, `retention_period 168h`, Compactor-Retention an, gRPC nur auf 127.0.0.1.
- `blackbox/blackbox.yml`: Modul `ws_handshake` laut Brief, zusätzlich `Host:` (HTTP/1.1-Pflicht).
- `grafana/provisioning/**`, `dashboards/overview.json` und `dashboards/slo.json`:
  - overview: joinable, Spieler, Instanz-Tabelle, Probe-Timeline, offene Verbindungen, Container-CPU/RAM, Fehlerlogs;
  - slo: SLI, Error Budget 30 d, Burn-Rates mit Schwellen, Anzahl joinbarer Instanzen.
- `lobby-exporter/lobby_exporter.py` + Test: alle Metriken laut Brief, Pollen im Hintergrund (≥ 15 s, Timeout 5 s, 1 MiB).
  - Unbekannte Statuswerte werden nie zu Labels.
  - Ist der Lobby-Poll älter als 4 Intervalle, gilt `labyrinth_lobby_up 0`.
- `deploy/scripts/render_targets.py` + Test: prod 10 Probes, staging 1. Exporter pro VM (app, db nur mit eigener VM, ops); cAdvisor über `"cadvisor": true` in der env-JSON.
- `deploy/db/set_monitor_password.sh`: `ALTER ROLE labyrinth_monitor PASSWORD` per `\getenv`, idempotent, bei jedem Deploy (die stack-Stufe ruft es nach `migrate.sh` auf).
- `deploy/ops/check_ops_config.py` + `test_ops_compose.py`:
  - Pins gleich wie in `tools.sh`;
  - Grafana-Härtung, Retention und ntfy-URL im gerenderten Compose-Config;
  - Audit.
- `tools/webhook-sink/` + Test, `tests/levels/full.sh`.

**Geändert**
- `deploy/db/compose.yml`: postgres-exporter (Host-Netz, `10.1.2.21:9187`, labyrinth_monitor über Loopback), `DB_MONITOR_PASSWORD` jetzt Pflicht.
- `render_env.py`: `DB_MONITOR_PASSWORD` in der db-Rolle, `GRAFANA_ADMIN_USER=admin` wird abgelehnt, Secret-Liste im Docstring.
- `deploy/envs/*.json`: prod/staging `cadvisor`. local zusätzlich `probe_host` und `scrape_addresses` (Compose-Servicenamen).
- `deploy/local/compose.override.yml`: agents + ops im selben Projekt, alles im `labyrinth`-Netz.
  - Prometheus lokal auf **127.0.0.1:19090**, weil lokaler Spielport 9 = 9090 ist.
  - Alertmanager → `webhook-sink`, lobby-exporter → Fake-Lobby.
  - README angepasst.
- `deploy/agents/compose.yml`: Pfad `../agents/alloy/...` und Alloy-Storage `/alloy-data` (siehe Befunde).
- `tests/levels/stack.sh`: ein Compose-Projekt mit allen sechs Dateien, ops-Rolle gerendert, Monitor-Passwort-Schritt, ops-Config-Check und Audit.
- Weitere Anpassungen:
  - `unit.sh`: `promtool test rules`, `promtool check config/rules`, `amtool check-config`, Dashboard-JSON;
  - `tools.sh`: `promtool`/`amtool`;
  - `dbstack.sh`: Monitor-Passwort;
  - `collect.sh`: Prometheus-Targets, -Alerts, -Rules;
  - `test_compose_audit.py`: Dateiset;
  - `lobby.py`: RecursionError.

## RED/GREEN
- **RED** (vor der Implementierung):
  - lobby-exporter- und render_targets-Tests: `ModuleNotFoundError`;
  - render_env: 3 FAIL (monitor password, admin, Keyset);
  - promtool: `no file match pattern ../slo.yml` usw., alle FAILED.
- **GREEN:**
  - Python: alle grün (lobby-exporter 11, render_targets/render_env 35, ops_compose 8, webhook-sink 1);
  - `promtool test rules`: 3× SUCCESS;
  - `promtool check config`: SUCCESS (3 Regeldateien, nur Warnungen für die zur Laufzeit erzeugten file_sd-Dateien);
  - `promtool check rules`: 2/7/12 Regeln;
  - `amtool check-config`: SUCCESS;
  - Loki `-verify-config`: ok.
- **Mutationsprobe:** Ohne `running == 1` in ContainerUnhealthy und ohne `max by` in GameInstanceDown (Label-Leak) schlagen die promtool-Tests fehl; nach dem Restore wieder SUCCESS.
- **lobby.py:** Der Test mit `b"[" * 100000` ist ohne den Fix rot, mit ihm grün.

## full-Stufe
Lauf `20261129T203017Z`, unit → image → stack → full: **44/44 PASS, 7:27 gesamt**. Die full-Stufe allein brauchte **158 s** (Budget 10 min).

| Check | Zeit | Ergebnis |
|---|---|---|
| full-ops-up | 32 s | 11 Dienste |
| full-targets-up | 0 s | 10 Jobs, alle up; `pg_up 1` |
| full-probe-101 | 6 s | traefik:9082/9083 → 101; Kontrolle traefik:9084 (offener Port ohne Spiel, Traefik 404) → Probe 0 |
| full-sli-joinable | 0 s | `labyrinth:joinable:bool{env="local"} = 1` über Fake-Lobby + Probe + echte `autoscaler.render_prom`-Datei |
| full-grafana-locked-down | 0 s | anonym 401, admin/admin 401, Basic Auth 401, 2 Dashboards, Überschreiben 400, 2 Datenquellen |
| full-loki-masked-logs | 20 s | 462 Game-Zeilen, 135 maskiert, 0 Treffer `smoke-<RUN_ID>`; Kontrolle: rohe Docker-Logs enthalten die Namen |
| full-alert-at-sink | 100 s | echter `ContainerUnhealthy` für local-2 am Sink; Labels genau `alertname, env, instance, severity`, Annotation `summary=ContainerUnhealthy local local-2`; url-Datei 0600 |

Nach dem Lauf sind keine `s2t-`-Container und keine `s2t-`-Volumes übrig.

## Probe-Adresse (Wahl und Begründung)
- **Produktion:** `<internal_ip>:<port>` (prod 10.1.2.20:9082–9091, staging 10.1.2.30:9182). Blackbox läuft in der ops-Bridge, also geht die Probe per NAT von 10.1.2.10 auf Traefiks Entry-Points, denselben Weg wie ein Spieler.
- **Lokal:** `traefik:<port>`, also Traefik auf dem `labyrinth`-Netz (172.30.82.2). Die Ports sind nur auf 127.0.0.1 des Laptops veröffentlicht, und das ist aus Containern nicht erreichbar. Blackbox hängt deshalb lokal am Stack-Netz.
  - Die Probe trifft so exakt Traefiks Entry-Point und Router `PathPrefix(/game)`.
  - Die Quelladresse ist die Blackbox-IP und nicht das Bridge-Gateway. Die Probes zählen damit nicht ins Per-IP-Limit der übrigen lokalen Tests.
  - Konfiguriert über `probe_host` in `local.json`.
- **Gemessen:** Blackbox hängt an jedes `send` ein `\n` an. Der Request endet deshalb mit `\r\n` + `\n`. Traefik (Go) akzeptiert das, und es bleibt kein Byte übrig, das das Spiel als WS-Frame liest.

## Befunde
1. **Bug in Task 8 (Alloy), behoben:** `--storage.path=/var/lib/alloy/data` liegt in `/var/lib/alloy` (alloy:alloy 0770). Root ohne Capabilities kommt dort nicht hinein, Alloy startete nie (Crash-Loop „permission denied“). Der Redaction-Test hatte das mit einem tmpfs über `/var/lib/alloy` verdeckt. Neu ist `/alloy-data`; das betrifft auch Produktion.
2. **Bug in `lobby.parse_servers`, behoben:** Tief verschachteltes JSON (`[[[…`, ~100 KB, also unter dem Body-Limit) löste `RecursionError` aus. Der Autoscaler fängt nur `OSError/ValueError/HTTPException`, eine böswillige Lobby hätte also jeden Lauf abgebrochen.
3. **`ContainerUnhealthy` mit `and running == 1`:** `labyrinth_instance_healthy` ist auch für gestoppte Instanzen 0. Ohne die Bedingung würde jede vom Autoscaler gestoppte Instanz alarmieren.
4. **Monitor-Passwort als Superuser (Peer-Socket) statt als Owner:** `ALTER ROLE` auf eine fremde Rolle braucht CREATEROLE (PG 16+ zusätzlich ADMIN OPTION), und das hat `labyrinth_owner` bewusst nicht. Abweichung von der Vorgabe „as owner“ mit diesem Grund.
5. **Lokal 19090 statt 9090 für Prometheus:** Kollision mit dem lokalen Spielport 9 (9082 + 8).

## Bedenken / manuelle Schritte offen
- **ufw (Task 12, cloud-init):**
  - ops: 3100 von 10.1.2.0/24 und 172.30.83.0/24; 9100, 8080, 3100 von **172.30.84.0/24** (Prometheus-Bridge → Exporter auf dem eigenen Host); 3000 für den Port-Forward;
  - db-prod: 9187 von 10.1.2.10;
  - app-VMs: Spielports und 8899/9100/8080 von 10.1.2.10.
- **cloud-init muss auf ops anlegen:** `/srv/data/{prometheus (65534), prometheus-targets, alertmanager (65534), loki (10001), grafana (472)}`. Fehlen sie, startet der Container nicht (fail-closed).
- **Deploy-Pipeline (Task 13):**
  - db: `set_monitor_password.sh` nach `migrate.sh` und danach `up -d postgres-exporter` (nur db-prod);
  - ops: `render_targets.py /srv/data/prometheus-targets prod staging`;
  - `DB_MONITOR_PASSWORD` als Environment-Secret (production, staging).
- **`public_ip` ist noch `s2-ip-unset`:** Bis tofu sie einträgt, findet der lobby-exporter keine eigenen Einträge, und prod/staging sind „nicht joinable“.
- **severity im Notification-Text:** Das Label `severity` steht mit im Text (alertname + env + instance + severity). Es ist kein personenbezogenes Datum, aber mehr als „nur alert + env + instance“. Wer das strenger will, routet über zwei Receiver statt eines Labels.
- **Text des ntfy-Templates nicht verifiziert:** Wie das `alertmanager`-Template von ntfy den Text formt, ist ungeprüft (lokal nie ntfy.sh). Es kann nur Labels und Annotations rendern, und die sind auf diese vier Werte begrenzt.
- **`BackupMissing` für staging:** setzt voraus, dass staging nächtlich sichert; sonst feuert er nach 26 h.
- **Grafana-Admin-Passwort:** `GF_SECURITY_ADMIN_PASSWORD` gilt nur beim ersten Start (leere DB). Eine Rotation läuft über `grafana cli admin reset-admin-password` (RUNBOOK).
- **Manuell (Person/Telefon):** ein echter Alert per ntfy.sh auf dem Handy (O-01/F-11, Tasks 10/17); Grafana-Login über VPN und öffentlichen Port 3000.

## Für „Global Constraints“ (Controller)
- Ops-Images (Tag + Digest):
  - `prom/prometheus:v3.5.0@sha256:63805ebb…4996`
  - `prom/alertmanager:v0.28.1@sha256:27c475db…15ba`
  - `prom/blackbox-exporter:v0.27.0@sha256:a50c4c0e…094d`
  - `prometheuscommunity/postgres-exporter:v0.17.1@sha256:38606faa…9b17`
  - `grafana/grafana:12.1.1@sha256:a1701c21…a47d`
  - Loki: der bestehende 3.5.7-Pin
- ops-Bridge `172.30.84.0/24`; lokaler Prometheus-Port 19090; Alloy-Storage `/alloy-data`.

---

## Fix-Runde 1 (Review)

**Commit:** `a3591e7` („Ops stack review fixes: bounded lobby counts, first-burst LogsDropped, no topic in env“), getrennt von `71833f3`.

**Laufergebnisse**
- `tests/check.sh full`: **ALL PASSED** (`20261129T205545Z`), 44/44 Checks, 7:45 gesamt, full-Stufe 172 s.
- Abgedeckte Checks: alle Unittests grün (lobby 6, autoscaler 25, lobby-exporter 12, render_targets/render_env, ops_compose 9, compose_audit); `promtool test rules` 3× SUCCESS; `promtool check config`, `amtool check-config`; shellcheck.
- Zwischenlauf `20261129T204717Z` FAIL in full-ops-up: Der Schreib-Container lief als Image-User `nobody`, und `chmod` nach `chown` braucht FOWNER. Behoben (`--user 0:0`, CHOWN+DAC_OVERRIDE+FOWNER, `set -e`, erst chmod, dann chown). Auch das erneute Rendern über eine vorhandene Datei ist getestet.

**1. Feindliche Spielerzahl (Important): Entscheidung „als fehlerhaft behandeln“**
- `lobby.parse_servers` überspringt Einträge, deren `currentPlayerCount` (Pflichtfeld) oder `maxPlayers` (falls vorhanden) kein int in 0..1000 ist, genau wie Einträge mit fehlendem Feld.
- Begründung: Die Zahl ist nicht vertrauenswürdig. Ein Eintrag mit unmöglichem Wert soll weder als „gelistet“ zählen noch eine Metrik erzeugen. Ein Clampen würde den gespooften Eintrag dagegen als unsere Instanz gelten lassen.
- Dokumentiert in `MAX_COUNT` und im Docstring.
- Tests:
  - `test_counts_outside_0_to_1000_are_malformed`: 4001 Ziffern, −1, 1001, maxPlayers −3 / 10^30 / "6", Grenzwert 1000 ok, maxPlayers optional;
  - Exporter-Test `test_hostile_player_count_keeps_the_scrape_parseable`: alle Werte |v| ≤ 1000, also parsebar. Python liest 4001 Neunen als inf, Prometheus lehnt die Seite ab.
- Die Autoscaler-Tests (25) bleiben grün.

**2. LogsDropped beim ersten Burst**
- Zusätzlicher Term: `or sum by (env) (loki_discarded_samples_total unless loki_discarded_samples_total offset 10m) > 0`.
- Neuer promtool-Fall: Die Serie erscheint erst bei Minute 3 mit 120; still bei 2m, feuert bei 4m.
- Mutationsprobe: Ohne den Term schlägt genau dieser Fall fehl.

**3. Monitor-Passwort im Log:** `SET log_min_error_statement = panic;` vor dem `ALTER ROLE` in derselben Session, mit Kommentar zum Grund (Alloy würde die Zeile nach Loki schicken).

**4. ntfy-Topic nicht mehr in Config.Env**
- Neu `deploy/ops/render_webhook_url.sh <datei>`:
  - URL aus `ALERT_WEBHOOK_URL` (lokal: Sink) oder aus `NTFY_TOPIC`; das Topic wird auf `[A-Za-z0-9_-]+` geprüft;
  - ein Wegwerf-Container (gepinntes Alertmanager-Image, `--network none`, read-only, nur CHOWN/DAC_OVERRIDE/FOWNER) schreibt die Datei in place mit 0600 und uid 65534;
  - die URL kommt über stdin, nicht über die Kommandozeile.
- compose: Alertmanager ohne environment und ohne Entrypoint-Wrapper. Die Datei wird read-only nach `/etc/alertmanager/webhook_url` gemountet (`${ALERTMANAGER_URL_FILE:-/srv/data/alertmanager-secret/webhook_url}`, `create_host_path: false`).
- Lokal: `ALERTMANAGER_URL_FILE` in der env-Datei, full_up rendert die Sink-URL.
- full-Check: Mode, Owner und URL `600 65534 http://webhook-sink:9000/alertmanager`; 0 Einträge mit `://` in Config.Env.
- `check_ops_config.py` prüft „kein ntfy/NTFY_TOPIC in env/command/entrypoint“ und den read-only-Mount; dazu ein Test.

**5. Kleinkram**
- slo.json-Panel heißt jetzt „Error budget left (15 days)“, Abfrage `[15d]` (Retention).
- `for:` bei SLOBurnFast/Slow entfernt, die Tests sind unverändert grün.
- slo_test.yml: Name und Kommentar des stillen Slow-Falls korrigiert (6h-Burn 2,8, 30m-Burn 33).
- Kopfkommentar von alertmanager.yml neu: Datei per Skript, Summary = alertname+env+instance.
- Alloy-Kommentar: „alloy:alloy, mode 0770“.
- `test_instance_prefix_is_the_env_name`: prüft alle env-JSONs.

**Neue manuelle Schritte / Pipeline**
- Auf ops muss das Verzeichnis `/srv/data/alertmanager-secret` existieren (beliebiger Owner, 0700).
- Der ops-Deploy ruft vor `compose up` `render_webhook_url.sh /srv/data/alertmanager-secret/webhook_url` mit `NTFY_TOPIC` aus der env-Datei auf (Task 12/13). Der Deploy-User braucht dafür Docker, was er für compose ohnehin hat.
