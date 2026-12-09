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

TODO: je Entscheidung 1–3 Sätze mit Begründung in eigenen Worten (Quelle:
`DESIGN.md` §4, D1–D15; `implementation/IMPLEMENTED.md`). Vorschlag für die
Tabelle:

| Entscheidung | Begründung |
|---|---|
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

TODO: Diagramm `architektur_stufe2.png` (noch zu erstellen) und kurze
Beschreibung: vier VMs (ops 10.1.2.10, app-prod .20, db-prod .21, app-staging .30)
im Netz 10.1.2.0/24 mit eigener öffentlicher IP; Ports nur aus dem VPN (22, 3000
→ ops; 9082–9091 → app-prod; 9182 → app-staging). Genutzte CloudStack-Dienste:
isoliertes Netz, Source-NAT-IP, Firewall, Port-Forwarding, VMs, Datenvolumes,
Snapshot-Policies, S3 (Object Storage). Abhängigkeiten: Lobby der LV, GitHub,
ghcr.io, ntfy.sh. RAM-Budget: TODO (Tabelle aus DESIGN §5.2).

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

TODO:
- Offene Cloud-Nachweise (aus der Tabelle in Kapitel 1).
- Restrisiken: Lobby-Squatting von vielen IPs, Nachrichtenfluten in einer offenen
  Verbindung (nur CPU-begrenzt), Staging testet den Netzweg App → DB nicht, die
  Plattform ist ein einzelner Server, Spring Boot 4-Migration offen (2 CVEs bis
  31.01.2027 akzeptiert), ein entfernter Team-Key bleibt bis zum nächsten Sync
  gültig.
- Was die Review des Plans geändert hat (DESIGN §12).
- Ausblick Stufe 3: ein Spiel ist an eine Instanz gebunden; die Übernahme durch
  einen anderen Server braucht eine Suche nach Spiel statt nach Instanz und
  Nebenläufigkeitskontrolle (DESIGN §10).
- Reflexion: TODO (Zusammenarbeit, Übergabe ohne den Ersteller, was wir anders
  machen würden).
