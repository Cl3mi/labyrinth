<!--
SCHREIBANLEITUNG (vor der Abgabe löschen)

- Abgabe: Mo 14.12.2026, 4–8 Seiten, Deutsch. Gliederung laut Folien: 1 Zielerreichung,
  2 Umsetzung und Entscheidungen, 3 Architektur, 4 Verifikation, 5 Offene Punkte und
  Reflexion. Qualität und Nachvollziehbarkeit vor Länge.
- Ton und Aufbau wie der Stufe-1-Bericht `../project_report.md`: kurze Sätze, Tabellen,
  konkrete Zahlen mit Datum, offen sagen, was nicht erreicht ist.
- Jede Aussage über ein Ergebnis braucht eine Nachweis-ID aus `evidence/INDEX.md`
  (z. B. „F-01, 6,31 s“). Ohne ID keine Behauptung.
- „erreicht“ nur, wenn alle Nachweise des Ziels bestanden sind. Lokal bewiesen, Cloud
  offen = „teilweise“. Fehlgeschlagene Läufe gehören in Kapitel 4 (sie stehen in INDEX).
- Entscheidungen (Kapitel 2) in eigenen Worten begründen. DESIGN-Abschnitte und
  D-Nummern dürfen genannt werden, ersetzen aber die Begründung nicht.
- Plan B, falls die Cloud-Schritte nicht rechtzeitig fertig werden: die Ziele bleiben
  „teilweise erreicht“ mit den lokalen Nachweisen, die Cloud-Schritte stehen in
  Kapitel 5 als offene Punkte. Nie etwas als erreicht melden, das nicht gemessen ist.
- QM-Durchsicht (So 13.12.): jede Zahl gegen INDEX prüfen, jedes „erreicht“ gegen
  die Nachweisdatei.
- Stellen mit TODO füllen oder streichen. Tabellen unten sind mit dem Stand vom
  09.12.2026 vorbefüllt (nur lokale Nachweise, kein Cloud-Apply).
- PDF-Export: z. B. `pandoc bericht_stufe2.md -o bericht_stufe2.pdf`.
-->

# Technischer Statusbericht Stufe 2: Engineer it for the Cloud

**Team 02** · Cloud Application Project WS 2026/27 · MCI Master DiBSE

**Autor:innen:** Miralem Djedovic, Fabian Egger, Clemens Huber, Romed Kelmer, Thomas Klammer, Christian Plattner

**Stand:** TODO (Datum der Abgabe)

---

## 1. Zielerreichung

**Aufgabe der Stufe:** TODO (1–2 Sätze aus den Folien: containerisiert, per IaC
bereitgestellt, überwacht, Auslieferung Staging → Prod, gesicherte Datenbank).

**Kurzfassung:** TODO (5–6 Sätze: was läuft seit wann wo, wichtigste Messwerte mit
ID, was offen ist). Stand 09.12.: alles lokal gebaut und getestet (Testlevel unit,
image, stack, full, faults, boot grün; CI grün, C-01), der erste Cloud-Apply ist
noch nicht erfolgt. Stufe 1 (`team02-game-01`) läuft unverändert weiter
(RC-01, I-05).

### Ziele und Nachweise

Status: **erreicht** / **teilweise** / **nicht erreicht**. Vorbefüllt mit den
lokalen Nachweisen vom 09.12.; Cloud-Nachweise als TODO.

| Ziel | Umsetzung | Nachweis (ID) | Status | Messwert |
|---|---|---|---|---|
| 2 Performance | Traefik vor bis zu 10 Spielcontainern, Limits je Quell-IP, CPU-Limit 0,5 je Container | lokal: ST-00, P-00, F-09 · Cloud: P-01..P-03, P-04 (TODO) | teilweise | Start bis routbar Median 9,70 s über Traefik (ST-00); Zug-Antwort p95 3 ms lokal (P-00); Cloud p95 bei 10 Spielen/40 Spielern: TODO |
| 4 Wiederherstellbarkeit | eigene DB-VM mit Datenvolume (fail-closed), nächtliche verschlüsselte Backups mit Object Lock, Snapshots, Restore vom Laptop | lokal: F-01, F-02, F-03, F-06, F-08, F-10, F-12, R-02 (lokal), R-08, S-18 (lokal) · Cloud: F-11, R-02/R-03 Staging, S-18, R-04, R-05, I-03 (TODO) | teilweise | Absturz → wieder routbar Median 6,31 s, Spieler zurück im selben Spiel (F-01); Restore-Fingerprints gleich (R-02 lokal); Restore-Drill auf Staging: TODO (< 30 min) |
| 5 Sicherheit | nur VPN-Quellen, Bastion, ufw als einzige Host-Firewall, DB-Rollen, Environment-Secrets, Traefik-Limits, Container-Härtung, Trivy/CodeQL/gitleaks | lokal: S-01, S-02, S-19, F-05, F-07 · GitHub: S-22 (**teilweise fehlgeschlagen**) · Cloud: S-03, S-11..S-16, S-20, S-21 (TODO) | teilweise | 5 von 200 Verbindungen einer IP angenommen (S-01); S-22: Pflicht-Checks für Merges nicht erzwungen (Regelsatz ohne Branch), TODO nach Korrektur |
| 6 Datenschutz | keine Spielernamen gespeichert (V3), Bereinigung nach 24 h/90 Tagen, Dumps ohne Snapshots, Maskierung in Logs, Verzeichnis `DATENSCHUTZ.md` | lokal: R-07, R-08, G-01, E2E-01 · Cloud: G-01 prod, G-02 (TODO) | teilweise | 0 Treffer für Testnamen und VPN-Adressen in Loki (G-01 lokal) |
| 7 Kontrollierte Auslieferung | GitHub Actions: Build, Tests, Scan, Push, Deploy Staging, Verify, Prod nur mit `live: true`; Freigabe = geprüfter, gemergter PR; Rollback = vorheriger Digest | C-01, D-03 (lokal) · Cloud: C-02, C-03, D-01 (TODO) | teilweise | CI grün (C-01); Rollback-Zeit: TODO (< 5 min) |
| 8 IaC | OpenTofu für Netz, IP, Regeln, VMs, Volumes, Snapshot-Policies; cloud-init; State verschlüsselt in S3; Plan-Guard | I-01 (nur Plan), B-01..B-03, B-05, I-05 · Cloud: I-02, I-03, I-04, S-20 (TODO) | teilweise | erster Plan: 10 Ressourcen anlegen, nichts ändern (I-01); `tofu plan` nach Apply: TODO |
| 9 Observability | Prometheus, Grafana, Loki, Alertmanager → ntfy; WebSocket-Probe | lokal: O-01/O-02, F-04 · Cloud: O-01 am Handy (TODO) | teilweise | Alarm 90,3 s nach Ausfall beim Empfänger (O-01 lokal) |
| 10 Dokumentation | `HANDOVER.md`, `RUNBOOK.md`, `DATENSCHUTZ.md`, `evidence/INDEX.md`, CHANGELOG | D-02 (offen) | nicht erreicht (offen) | – |
| 11 Kosten | Kapazitätsplanung aus Messungen (RAM-Budget 12 GB) | M-00, M-01, B-04 · K-01 (TODO) | teilweise | Spitze 158,8 MiB je Container → 10 Container passen in 3,6 GB (M-00); Kostentabelle: TODO |
| Container | Multi-Stage-Image, nicht root, read-only, Deploy nach Digest | ST-00, D-03 (lokal) · D-03 Staging (TODO) | teilweise | alle Spielcontainer auf dem deployten Digest (D-03 lokal) |
| SRE-Grundlagen | SLOs, Error Budget, Burn-Rate-Alarme, Runbook, Game Day | A-01, GD-01/PM-01 (TODO) | nicht erreicht (offen) | Verfügbarkeit: TODO, **Messfenster nur ca. 1 Tag** (Go-live bis 13.12. 20:00) |

**Anti-Ziel Stufe 1 unberührt:** RC-01 (der Stufe-1-Autoscaler kann Stufe-2-Einträge
nicht übernehmen), I-05 (Snapshot vor/nach jedem Apply identisch; nach dem Apply:
TODO).

---

## 2. Umsetzung und Entscheidungen

Jede Entscheidung mit Begründung und Preis; die Langfassung mit verworfenen
Alternativen steht in `DESIGN.md` §4 (D1–D15).

| Entscheidung | Begründung (und Preis) |
|---|---|
| Eigenes Netz `team02-s2` (10.1.2.0/24) mit eigener öffentlicher IP neben Stufe 1 (D1) | Stufe 1 bleibt eine unberührte Insel: OpenTofu kennt sie nicht, keine Regel teilt sich eine IP mit Code-verwalteten Regeln, also kann kein Apply sie verändern (geprüft vor/nach jedem Apply, I-05). Preis: eine zusätzliche IP (3,11 €/Monat). |
| Cutover = Stufe-1-VM stoppen, Rollback = wieder starten (D2) | Clients finden Server über die Lobby, nicht über feste Ports; beide Stufen laufen daher parallel. Rückweg in 28 s (in Stufe 1 gemessen) ohne Regeländerung. |
| Eigene Staging-VM, Postgres dort als Container (D3) | Echte Trennung von Prod bei gleichem Image. Preis: Staging testet den Netzweg App → DB-VM und das Log-Shipping nicht (beides lokal und auf Prod geprüft). |
| cloud-init statt Ansible, Änderung = VM ersetzen (D4) | Kein SSH zum Provisionieren, ein Werkzeug, unveränderliche VMs; Daten liegen auf eigenen Volumes, die „fail-closed“ eingebunden werden (ohne Marker startet keine leere DB). Eine geänderte User Data erzwingt per Hash eine Ersetzung, Team-Schlüssel ausgenommen. |
| Eigene DB-VM für Prod, zwei DB-Rollen (D5) | App-VMs werden zustandslos (Vorbereitung Stufe 3), die DB ist von außen nicht erreichbar. Spielcontainer kennen nur `labyrinth_app` (keine DDL); Migrationen laufen im Pipeline-Job mit `labyrinth_owner`. |
| Backups: age-verschlüsselt, Object Lock „Compliance“ 14 Tage, Restore vom Laptop (D6) | Selbst mit unserem eigenen S3-Schlüssel kann niemand eine Sicherung vor Ablauf löschen (Governance hätte der Schlüssel umgehen können). Der private Schlüssel erreicht nie eine VM. Snapshot-Zeilen mit Spielernamen sind vom Dump ausgenommen. |
| Runner auf der ops-VM, Deploy per Image-Digest, Rollout mit Drain (D7) | App-VMs brauchen keinen Agenten mit Docker-Rechten; ein Digest ist im Gegensatz zu einem Tag unveränderlich. Instanzen werden erst ersetzt, wenn sie leer sind (max. 10 min, dann Snapshot-Restore); ein Rollback überspringt den Drain (< 5 min). |
| Keine Pflicht-Reviewer für Prod; Freigabe = geprüfter, gemergter PR + `live` in `prod.json` (R41) | Das Team ist klein und nicht ständig erreichbar; das Gate ist im Code nachvollziehbar und testbar (`prod-gate`, Workflow-Sicherheitstest). Preis: innerhalb eines Laufs gibt es keinen menschlichen Halt zwischen Staging und Prod. |
| `tofu` läuft vom Laptop, State verschlüsselt in S3 mit Lock (D9) | API-Schlüssel sind persönlich, und die ops-VM wird selbst von `tofu` erstellt (Henne-Ei). Vor jedem Apply prüft `plan_guard.sh` den Plan (keine Löschungen ohne ausdrückliche Freigabe). |
| Nur Environment-Secrets, je Umgebung ein eigener Deploy-Schlüssel (D10) | Repository-Secrets wären für jeden Workflow auf jedem Branch sichtbar. Deploy-Schlüssel gelten nur von ops aus (`from="10.1.2.10"`). Vault wäre ein weiterer Dienst zum Betreiben und Absichern. |
| Prometheus/Grafana/Loki/Alertmanager → ntfy; die Probe prüft das Spiel, nicht Traefik (D11) | Ein TCP-Check würde auch bei totem Spiel gelingen; der WebSocket-Handshake auf `/game` (101) nicht. SLO-Alarme mit zwei Burn-Rate-Fenstern statt einer festen Schwelle. |
| Datenschutz: keine Spielernamen speichern, Fristen 24 h / 90 Tage, Maskierung in Logs (D12) | Namen wurden nur geschrieben, nie gelesen; Migration V3 entfernt die Spalte. Laufende Spiele behalten Namen nur, solange sie zur Wiederaufnahme nötig sind. Details: `DATENSCHUTZ.md`. |
| Robustheit gegen andere Gruppen ohne Spiel-Code-Änderung: Traefik-Limits je Quell-IP, Container-Härtung, ufw als einzige Firewall (D13) | Die echte Quell-IP wird verwendet, nie `X-Forwarded-For`. Kein Container veröffentlicht Ports an Docker vorbei. Restrisiken (Lobby-Squatting, Nachrichtenfluten in offener Verbindung) sind in Kapitel 5 benannt. |
| Fake-Lobby für lokale Tests und CI (D15) | Kein Test meldet sich in der gemeinsamen Lobby an; Spoofing und hängende Lobby sind testbar, ohne andere Gruppen zu stören. |
| Portweiterleitungen und Snapshot-Policies per Skript statt Provider-Ressource (R45, 12.12.) | Der CloudStack-Provider 0.7.0 findet Projekt-VMs beim Anlegen einer Portweiterleitung nicht (bekannter Fehler, upstream #355); der erste Apply scheiterte daran. Die Skripte rufen `cmk` mit dem Projekt auf, bleiben Teil des Applies und entfernen nicht gewollte Regeln wie zuvor. Preis: `tofu` erkennt Abweichungen dort nicht mehr selbst; die API-Prüfung S-20 deckt das ab. |

---|---|
| Eigenes Netz `team02-s2` neben Stufe 1 (D1) | TODO |
| Cutover = Stufe-1-VM stoppen, Rollback = starten (D2) | TODO |
| Eigene Staging-VM, Postgres dort als Container (D3) | TODO |
| cloud-init statt Ansible, Änderung = VM ersetzen (D4) | TODO |
| Eigene DB-VM für Prod, zwei DB-Rollen (D5) | TODO |
| Backups: age, Object Lock Compliance, Restore vom Laptop (D6) | TODO |
| Runner auf ops, Deploy per Digest, Drain-Rollout (D7) | TODO |
| Keine Pflicht-Reviewer für Prod; Freigabe = geprüfter PR + `live` | TODO (Begründung: Team abwesend/klein, Gate im Code nachvollziehbar; Kosten: kein menschlicher Halt zwischen Staging und Prod in einem Lauf) |
| tofu vom Laptop, State verschlüsselt in S3 (D9) | TODO |
| Nur Environment-Secrets (D10) | TODO |
| Observability-Stack, Probe prüft das Spiel statt Traefik (D11) | TODO |
| Datenschutz: keine Namen speichern (D12) | TODO |
| Robustheit gegen andere Gruppen: Traefik-Limits, Härtung (D13) | TODO |
| Fake-Lobby für lokale Tests (D15) | TODO |

---

## 3. Architektur

![Architektur Stufe 2](architektur_stufe2.png)

Stufe 2 läuft in einem eigenen isolierten Netz `team02-s2` (10.1.2.0/24) mit einer
eigenen Source-NAT-IP (172.16.20.22) neben dem unveränderten Stufe-1-Netz. Alle
Ports sind nur aus dem VPN (10.98.0.0/16) erreichbar:

| Öffentlicher Port | Ziel | Zweck |
|---|---|---|
| 22 | ops 10.1.2.10 | Bastion (SSH für Team und Deploy) |
| 3000 | ops | Grafana |
| 9082–9091 | app-prod 10.1.2.20 | bis zu 10 Spielinstanzen hinter Traefik |
| 9182 | app-staging 10.1.2.30 | eine Staging-Instanz |

db-prod (10.1.2.21) hat keinen öffentlichen Port; Postgres nimmt nur Verbindungen
von app-prod an (ufw). Jede VM hat ufw als einzige Host-Firewall.

**Genutzte CloudStack-Dienste:** isoliertes Netz mit virtuellem Router,
Source-NAT-IP, Firewall- und Portweiterleitungsregeln, VMs aus Compute Offerings,
Datenvolumes, Snapshot-Policies, Object Storage (S3) für den Tofu-State und die
Backups (Object Lock). **Weitere Technologien:** OpenTofu, cloud-init, Docker
Compose, Traefik, GitHub Actions mit selbst gehostetem Runner auf ops, GHCR,
Prometheus, Grafana, Loki/Alloy, Alertmanager, age. **Externe Abhängigkeiten:**
Lobby der LV (`mgmt.dvl.spalx.dev`), GitHub/GHCR, ntfy.sh, NetBird-VPN.

**RAM-Budget (Limit 12 GB, voll ausgenutzt):**

| VM | Offering | RAM | Volumes | Dienste |
|---|---|---|---|---|
| team02-game-01 (Stufe 1) | s2.2c4g | 4 GB | root | Rückfallebene, nicht in Tofu |
| team02-app-prod | s2.2c4g | 4 GB | root | 10 Spielcontainer, Traefik, Autoscaler, Agenten |
| team02-db-prod | s2.1c1g | 1 GB | root + 10 GB | Postgres 17, Exporter, Backup-Job |
| team02-app-staging | s2.1c1g | 1 GB | root + 10 GB | 1 Spielcontainer, Postgres-Container, Traefik, Backup-Job |
| team02-ops | s2.2c2g | 2 GB | root + 20 GB | Runner, Monitoring-Stack, Bastion |

Die Kapazität für app-prod ist gemessen, nicht geschätzt: Spitze 158,8 MiB je
Spielcontainer, also passen 10 Container plus 600 MB in 3,6 GB (M-00).

---

## 4. Verifikation

TODO: Vorgehen (Kriterium und Negativkontrolle vor dem Lauf festgelegt,
fehlgeschlagene Läufe bleiben) und eine Auswahl der Ergebnisse aus
`evidence/INDEX.md`, inklusive der Fehlschläge, z. B.:

- F-03 lokal: ein Lauf mit 15,44 s (> 15 s) fehlgeschlagen, danach Messung unter Last;
  Leerlauf-Kaltstart auf Staging: TODO.
- F-08: `docker pause` wurde zunächst nie geheilt (Lücke im Autoscaler), behoben.
- D-03: erster Deploy brach ab (Zählfehler unter `set -e`), behoben und abgesichert.
- S-22: Regelsatz ohne Branch-Bedingung, Pflicht-Checks nicht erzwungen.
- Cloud-Ergebnisse: TODO.

---

## 5. Offene Punkte und Reflexion

**Offene Nachweise:** TODO (Stand bei Abgabe aus Kapitel 1 übernehmen: jede Zeile
„teilweise“ mit den Cloud-Prüfungen, die nicht gelaufen sind).

**Bekannte Restrisiken**
- Lobby-Squatting von vielen IPs und Nachrichtenfluten innerhalb einer offenen
  Verbindung (nur durch CPU-Limits begrenzt): ohne Änderungen am Spiel-Code nicht
  lösbar, bewusst akzeptiert. Lobby-Spoofing kann uns höchstens hochskalieren
  lassen, nie ein laufendes Spiel stoppen.
- Staging teilt sich eine VM für App und DB und verschickt keine Logs; den Netzweg
  App → DB und das Log-Shipping prüfen wir lokal und auf Prod.
- Die Plattform ist ein einzelner Server; unser Verfügbarkeits-SLO hängt davon ab.
  Angekündigte Plattformausfälle zählen nicht gegen das Error Budget und werden
  gesondert aufgeführt.
- Kein RAM-Spielraum, solange die Stufe-1-VM als Rückfallebene existiert (12 GB
  voll belegt).
- Spring-Boot-4-Migration offen: 2 CVEs bis 31.01.2027 bewusst akzeptiert.
- Ein entfernter Team-Schlüssel bleibt auf laufenden VMs bis zum nächsten
  `team_users.sh`-Lauf gültig.
- Portweiterleitungen und Snapshot-Policies laufen über Skripte, weil der
  Provider 0.7.0 Projekt-Ressourcen nicht findet (upstream #355). Sobald ein
  korrigiertes Release erscheint, sollten sie zurück in Provider-Ressourcen.

**Was der erste echte Cloud-Lauf gezeigt hat (12.12.).** Alles war lokal getestet
(Unit-, Image-, Stack-, Fehler- und QEMU-Boot-Tests), trotzdem scheiterte der erste
Apply an drei Stellen, die lokal nicht sichtbar waren:
1. zwei Provider-Fehler mit Projekt-Ressourcen (siehe oben), die nur gegen die
   echte API auftreten — die Mock-Tests von `tofu test` können sie nicht finden;
2. auf dem Ubuntu-Image der Plattform startet sshd per Socket-Aktivierung, daher
   fehlte `/run/sshd` beim ersten Boot und die Einrichtung brach vor dem
   Datenvolume ab. Der Boot-Test hatte das verdeckt, weil seine eigene
   SSH-Verbindung das Verzeichnis vorher anlegt;
3. auf ops blieb das unbemerkt, weil cloud-init alle `runcmd`-Einträge als ein
   Skript ausführt und nur der letzte Exit-Code zählt.
Alle drei sind behoben und mit Tests abgesichert. Die Lehre: lokale Tests ersetzen
den frühen Durchstich in die echte Umgebung nicht. Wir hätten den ersten Apply
früher machen sollen statt zuerst alles lokal fertigzustellen.

**Ausblick Stufe 3.** Heute ist ein Spiel an eine Instanz gebunden
(`game.instance_id`); nach einem Absturz setzt nur dieselbe Instanz es fort. Für
mehrere Server pro Spiel braucht es eine Suche nach Spiel statt nach Instanz und
Nebenläufigkeitskontrolle bei der Übernahme (die Snapshot-Tabelle hat dafür
bereits eine `version`-Spalte). Load Balancing und Autoscaling über mehrere
App-VMs setzen auf der zustandslosen App-VM und der eigenen DB-VM aus Stufe 2 auf.

**Reflexion.** TODO (Team: Zusammenarbeit, Übergabe, was wir anders machen würden).
