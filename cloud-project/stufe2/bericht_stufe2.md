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

**Stand:** 12.12.2026 (vor der QM-Prüfung; offene Nachweise sind als solche markiert)

---

## 1. Zielerreichung

**Aufgabe der Stufe:** Die Spieleserver-Anwendung wird containerisiert, per
Infrastructure as Code reproduzierbar bereitgestellt, über eine Pipeline von
Staging nach Produktion ausgeliefert, abgesichert, überwacht und mit persistentem,
gesichertem Speicher ausgestattet.

**Kurzfassung:** Stufe 2 läuft seit 12.12.2026, 15:50 UTC produktiv in einem
eigenen CloudStack-Netz; die Stufe 1 lief bis dahin unverändert daneben (I-05 vor
und nach jedem Apply identisch) und ist seit dem Abend des 12.12. als Snapshot und
Template geparkt (PK-01). Vier VMs entstehen vollständig aus OpenTofu und cloud-init
(`tofu plan` danach ohne Änderungen, I-02); Auslieferung über GitHub Actions per
Image-Digest, Staging wird automatisch geprüft, Prod nur mit `live` (C-02, C-03).
Unter 10 parallelen Spielen mit 40 Spielern antwortet der Server im p95 in 48 ms
(P-01, Ziel < 200 ms); ein abgestürzter Spielserver ist nach 7 s wieder erreichbar
(F-11), ein Restore aus der verschlüsselten, unlöschbaren Sicherung dauert 15 s
(R-03). Spielernamen werden weder gespeichert noch in Loki abgelegt (G-01, G-02).
Offen sind vor allem: die
Verfügbarkeitsmessung bis 13.12.
20:00 (A-01), und der Game Day.

### Ziele und Nachweise

Status: **erreicht** / **teilweise** / **nicht erreicht**. „Erreicht“ nur, wenn alle
zugehörigen Prüfungen bestanden sind; Nachweise in `evidence/INDEX.md`.

| Ziel | Umsetzung | Nachweis (ID) | Status | Messwert |
|---|---|---|---|---|
| 2 Performance | Traefik vor bis zu 10 Spielcontainern, Limits je Quell-IP, CPU-Limit 0,5 je Container | ST-00, P-00, F-09 (lokal) · P-01, P-04 (Prod) · F-03 (Staging) | erreicht | Zug-Antwort p95 54 / 48 / 47 ms, Median 48 ms bei 10 Spielen × 4 Spielern (P-01); Stresstest bis 64 Rotationen je Zug: p95 ≤ 48 ms, 0 Fehler, CPU ≤ 73 % — Grenze ist die Zulassung (10 × 4 Spieler), nicht die Leistung (P-04); Kaltstart routbar 6,66 s bei 0,5 CPU (F-03) |
| 4 Wiederherstellbarkeit | eigene DB-VM mit Datenvolume (fail-closed), nächtliche age-verschlüsselte Backups mit Object Lock, Snapshots, Restore vom Laptop | F-01, F-02, F-06, F-08, F-10, F-12, R-08 (lokal) · R-02, R-03, S-18, F-11, I-03 (Staging) · R-04, R-06, F-21 (Cloud) · R-05 (13.12.) | erreicht | Restore-Drill: Tabelle gelöscht → wiederhergestellt in 15 s, Fingerprints gleich (R-03); Absturz → routbar Median 7,01 s (F-11); VM ersetzt, Daten erhalten (I-03, 1:32 min); Löschen gesperrter Backups abgewiesen (S-18); Kopie aus Volume-Snapshot mit gleichem Fingerprint in ~45 s (R-06); app-prod nach Neustart in 51 s wieder in der Lobby (F-21); erste nächtliche Prod-Sicherung am 13.12. 03:01 vorhanden, Alarme still (R-05) |
| 5 Sicherheit | nur VPN-Quellen, Bastion, ufw als einzige Host-Firewall, DB-Rollen, Environment-Secrets, Traefik-Limits, Container-Härtung, Trivy/CodeQL/gitleaks | S-01, S-02, S-19, F-05, F-07 (lokal) · S-03, S-11..S-16, S-20, S-21, S-22 (Cloud/GitHub) | erreicht | 5 von 200 Verbindungen einer IP angenommen, 195 × 429 (S-11); Quelladressen kommen unmaskiert an, eine zweite Quelle wird zugelassen, während die erste ihr Limit ausschöpft (S-03, mit zweiter Quelle aus dem internen Netz statt zweitem Laptop); öffentlich nur 22, 3000, 9082–9091, 9182 (S-13); DB nur von app-prod erreichbar (S-16); 0 CRITICAL im Image (S-15); keine Secrets in Historie und State (S-21) |
| 6 Datenschutz | keine Spielernamen gespeichert (V3), Bereinigung nach 24 h/90 Tagen, Dumps ohne Snapshot-Zeilen, Maskierung in Logs, Verzeichnis `DATENSCHUTZ.md` | R-07, R-08, G-01, E2E-01 (lokal) · G-01, G-02 (Prod) · R-02 (Staging) | erreicht | 0 Treffer für Testnamen und VPN-Adressen in Loki nach einem Prod-Spiel (G-01); keine Spalte `username` (G-02); Dump enthält keine Snapshot-Zeilen (R-02) |
| 7 Kontrollierte Auslieferung | GitHub Actions: Build, Tests, Scan, Push, Deploy Staging, Verify, Prod nur mit `live: true`; Freigabe = geprüfter, gemergter PR; Rollback = vorheriger Digest | C-01, C-02, C-03, D-01, D-03, S-22 | erreicht | Pipeline grün bis Prod (C-03); Merge erfordert 1 Review und grüne Checks (S-22); Rollback per „Run workflow“: Staging nach 42 s, Prod nach 2:08 min auf dem vorherigen Image (D-01, Ziel < 5 min). Ein Fehler der Prod-Prüfung (prüfte immer Instanz 1) wurde dabei gefunden und behoben |
| 8 IaC | OpenTofu für Netz, IP, Regeln, VMs, Volumes, Snapshot-Policies; cloud-init; State verschlüsselt in S3; Plan-Guard | I-01, I-02, I-03, I-04, I-05, S-20, B-01..B-05 | erreicht | Nach jedem Apply `tofu plan` ohne Änderungen (I-02); Stufe 1 unverändert (I-05); Regeln per API = Soll (S-20) |
| 9 Observability | Prometheus, Grafana, Loki, Alertmanager → ntfy; WebSocket-Probe auf das Spiel | O-01/O-02, F-04 (lokal) · O-01 (Staging) · A-01-Negativkontrolle | erreicht | hängender Spielserver → Alarm aktiv nach 81 s, an ntfy versandt ≤ 96 s, 0 Fehlschläge, Push kommt am Handy an (O-01); Verfügbarkeits-SLI sieht einen 5-min-Ausfall korrekt (0,75 statt erwartet 0,748). Lücke gefunden: cAdvisor lieferte in der Cloud keine Container-Metriken → behoben, neuer Alarm `ContainerMetricsMissing`, in der Cloud bestätigt (POSTMORTEM.md) |
| 10 Dokumentation | `HANDOVER.md`, `RUNBOOK.md`, `DATENSCHUTZ.md`, `evidence/INDEX.md`, CHANGELOG, Architekturbild | D-02 (offen) | teilweise | RUNBOOK-Schritte im Staging-Nachweis selbst benutzt (Kapitel 4); unabhängige Nachprüfung durch ein Teammitglied offen (D-02) |
| 11 Kosten | Kapazitätsplanung aus Messungen (RAM-Budget 12 GB), Kosten je Ressource, Stufe 1 nach dem Go-live geparkt | M-00, M-01, M-02, B-04 · K-01 · PK-01 | teilweise | Stufe 1 gemessen 59,06 €/Monat; Stufe 2 geschätzt ~150 €/Monat statt ~209 € mit laufender Stufe 1 (K-01); RAM in der Cloud gemessen, app-prod ≤ 2,1 von 3,8 GiB (M-02); Messung nach Abrechnung der Plattform offen |
| Container | Multi-Stage-Image, nicht root, read-only, Deploy nach Digest | ST-00, D-03 (lokal, Staging) | erreicht | alle Spielcontainer auf dem deployten Digest, geprüft im Host-Audit (D-03) |
| SRE-Grundlagen | SLOs, Error Budget, Burn-Rate-Alarme, Runbook, Game Day | A-01 (läuft), PM-01 · GD-01 (offen) | teilweise | Go-live 12.12. 15:50 UTC; Zwischenstand 93,3 % (18:34) nach Lasttest, Stresstest und Neustart-Test auf Prod; die Burn-Rate-Alarme haben darauf angeschlagen. Hochrechnung bis 13.12. 20:00: ≈ 99,35 % gemessen, **unter dem Ziel 99,5 %**; ≈ 99,64 % ohne einen nachgewiesenen Messfehler während des Stresstests (A-01). Zwischenstand 13.12. 08:32 UTC: 98,93 % gemessen seit Go-live (A-01); Endwert: TODO. Postmortem (PM-01) |

**Anti-Ziel Stufe 1 unberührt:** RC-01 (der Stufe-1-Autoscaler kann Stufe-2-Einträge
nicht übernehmen), I-05 (Snapshot vor und nach jedem Apply vom 12.12.
identisch). Danach wurde die Stufe 1 bewusst geparkt (Cutover, PK-01): VM gestoppt,
Systemplatte als Snapshot und Template gesichert, VM gelöscht; Netz, IP und
Firewall-Regeln bleiben, Wiederherstellung in ca. 5 min (RUNBOOK §13).

---

## 2. Umsetzung und Entscheidungen

Jede Entscheidung mit Begründung und Preis; die Langfassung mit verworfenen
Alternativen steht in `DESIGN.md` §4 (D1–D15).

| Entscheidung | Begründung (und Preis) |
|---|---|
| Eigenes Netz `team02-s2` (10.1.2.0/24) mit eigener öffentlicher IP neben Stufe 1 (D1) | Stufe 1 bleibt eine unberührte Insel: OpenTofu kennt sie nicht, keine Regel teilt sich eine IP mit Code-verwalteten Regeln, also kann kein Apply sie verändern (geprüft vor/nach jedem Apply, I-05). Preis: eine zusätzliche IP (3,11 €/Monat). |
| Cutover = Stufe 1 parken: Snapshot + Template, VM löschen (D2, umgesetzt 12.12.) | Clients finden Server über die Lobby, nicht über feste Ports; beide Stufen liefen daher bis zum Go-live parallel. Eine gestoppte VM zählt weiter gegen die 12 GB und kostet weiter, nur Löschen gibt RAM frei: 4 GB und 2 vCPU für Stufe 3. Preis: der Rückweg dauert ca. 5 min statt 28 s (PK-01, RUNBOOK §13). |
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

**RAM-Budget (Limit 12 GB; bis 12.12. voll ausgenutzt, seit dem Parken der Stufe 1 8 GB belegt):**

| VM | Offering | RAM | Volumes | Dienste |
|---|---|---|---|---|
| team02-game-01 (Stufe 1) | s2.2c4g | ~~4 GB~~ 0 | – | seit 12.12. geparkt (Snapshot + Template), nicht in Tofu |
| team02-app-prod | s2.2c4g | 4 GB | root | 10 Spielcontainer, Traefik, Autoscaler, Agenten |
| team02-db-prod | s2.1c1g | 1 GB | root + 10 GB | Postgres 17, Exporter, Backup-Job |
| team02-app-staging | s2.1c1g | 1 GB | root + 10 GB | 1 Spielcontainer, Postgres-Container, Traefik, Backup-Job |
| team02-ops | s2.2c2g | 2 GB | root + 20 GB | Runner, Monitoring-Stack, Bastion |

**Welche VM welche Dienste betreibt, und warum:**

| VM | Dienste | Warum genau hier |
|---|---|---|
| team02-app-prod | 10 Spielcontainer, Traefik, Autoscaler, node-exporter, cAdvisor, Alloy | Einzige VM, die Spielverkehr annimmt; zustandslos (Daten liegen auf db-prod), damit sie in Stufe 3 vervielfacht werden kann. Hat bewusst keinen Deploy-Agenten mit Docker-Rechten (D7) und keinen Swap, weil Latenz zählt. |
| team02-db-prod | Postgres 17, postgres-exporter, node-exporter, Alloy, nächtlicher Backup-Job | Eigene VM mit eigenem Datenvolume (D5): Daten überleben das Ersetzen der VM, die DB ist von außen nicht erreichbar, nur app-prod darf auf 5432. Der Backup-Job läuft hier, weil der Dump lokal entsteht und dann age-verschlüsselt nach S3 geht. |
| team02-app-staging | 1 Spielcontainer, Postgres-Container, Traefik, node-exporter, Backup-Job | Echte Trennung von Prod bei gleichem Image (D3). Wegen des 12-GB-Limits teilen sich App und DB eine VM und nur ein Agent läuft; deshalb testet Staging weder den Netzweg App → DB noch das Log-Shipping. |
| team02-ops | GitHub-Runner, Prometheus, Grafana, Alertmanager, Loki, blackbox-exporter, lobby-exporter, Bastion | Betriebsplatz außerhalb der Spiel-VMs (D7, D11): Der Runner liegt im Cloud-Netz, weil GitHub-gehostete Runner das VPN nicht erreichen; er deployt auf Staging und Prod. Das Monitoring liegt hier, damit ein Ausfall von app-prod die Alarme nicht mitreißt. ops ist auch die einzige SSH-Tür von außen (ProxyJump). |
| team02-game-01 (Stufe 1) | – (seit 12.12. geparkt) | Rückfallweg bis zum Go-live von Stufe 2; geparkt, weil gestoppte VMs weiter gegen die 12 GB zählen (D2). |

Die Kapazität für app-prod ist gemessen, nicht geschätzt: lokal Spitze 158,8 MiB je
Spielcontainer, also passen 10 Container plus 600 MB in 3,6 GB (M-00). In der Cloud
bestätigt (M-02): unter Last und im Stresstest nutzt app-prod höchstens 2,1 von
3,8 GiB, ein Spielcontainer höchstens 146 MiB; db-prod und app-staging je ≤ 0,5 von
0,9 GiB, ops 0,9 von 1,9 GiB.

---

## 4. Verifikation

**Vorgehen.** Jede Prüfung steht in `evidence/INDEX.md` mit Ziel, Prüfschritt,
Bestehenskriterium und – wo möglich – einer Negativkontrolle, **bevor** sie zum
ersten Mal läuft; Kriterien werden nach einem Ergebnis nicht mehr geändert.
Jeder Lauf hat eine Datei `evidence/<Datum>_<ID>.txt` mit Befehlen, Zeiten (UTC),
Git-Stand, Image-Digest, Rohausgabe und Ergebnis. Fehlgeschlagene Läufe bleiben
stehen. Lokal läuft alles über `tests/check.sh` (Unit-, Image-, Stack-, Full-,
Fehler- und QEMU-Boot-Ebene); CI führt die schnellen Ebenen bei jedem PR aus.
Die Cloud-Prüfungen liefen vor dem Merge über einen kurzlebigen Prüf-Branch, der
danach samt seiner Umgebungsfreigaben wieder gelöscht wurde.

**Ausgewählte Ergebnisse in der Cloud (12.12.2026)**

| ID | Prüfung | Kriterium | Ergebnis |
|---|---|---|---|
| I-02, I-05 | `tofu plan` nach jedem Apply; Stufe 1 vorher/nachher | keine Änderung; identisch | bestanden |
| C-02, C-03 | Pipeline bis Staging bzw. Prod | grün inkl. Host-Audit und Spiel-Prüfung | bestanden |
| R-03 | Tabelle auf Staging löschen, vom Laptop wiederherstellen | Fingerprints gleich, < 30 min | bestanden, 15 s |
| S-18 | gesperrte Sicherung löschen (auch mit Bypass) | abgewiesen | bestanden |
| F-11 | JVM-Absturz (SIGSEGV), 3 Läufe | wieder routbar < 12 s | bestanden, 7,01 / 6,30 / 7,17 s |
| F-03 | Kaltstart bei gestoppter DB, 0,5 CPU | healthy < 15 s, routbar < 12 s | bestanden, ≤ 9,68 / 6,66 s |
| O-01 | hängender Spielserver | Alarm am Empfänger < 2 min | bestanden, an ntfy ≤ 96 s, am Handy angekommen |
| I-03 | VM-Ersetzung durch Code-Änderung | Ersetzung, Daten erhalten | bestanden, 1:32 min bis VM mit Daten |
| P-01 | 10 Spiele × 4 Spieler, 3 Läufe | p95 < 200 ms | bestanden, Median 48 ms (ein Laptop statt zwei) |
| S-11, S-12 | Verbindungsflut, fehlerhafte Nachrichten | ≤ 5 je IP, Container bleibt | bestanden, 5 von 200 |
| S-13, S-14, S-20 | Portscans, Regeln per API | nur Soll-Ports | bestanden |
| G-01, G-02 | Prod-Spiel „Alice“/„Bob“, Loki-Suche; Tabellenschema | 0 Treffer; keine Namensspalte | bestanden |
| S-21, S-22 | Secrets in Historie/State; Branch-Regeln | keine; Review + Checks erzwungen | bestanden (S-22 im zweiten Anlauf) |
| S-03 | 6 Verbindungen von einer Quelle, gleichzeitig eine zweite Quelle | 6. abgewiesen, zweite Quelle zugelassen | bestanden (zweite Quelle intern statt zweiter Laptop) |
| A-01 Negativkontrolle | Staging-Spiel 302 s gestoppt | SLI sinkt entsprechend | bestanden, 0,75 (erwartet 0,748) |
| P-04 | Last bis 64 Rotationen je Zug | Bruchpunkt finden | keiner unterhalb der Zulassungsgrenze; p95 ≤ 48 ms |
| R-06 | Kopie aus Volume-Snapshot | Fingerprints gleich | bestanden, ~45 s |
| F-21 | Neustart app-prod per API | < 60 s zurück in der Lobby | bestanden, 51,4 s |
| D-01 | Rollback auf den vorherigen Digest | < 5 min | bestanden, Staging 42 s, Prod 2:08 min |

**Fehlschläge und was daraus wurde**
- **Erster Apply (I-01):** zwei Fehler des CloudStack-Providers mit
  Projekt-Ressourcen (Portweiterleitung, Snapshot-Policy) → durch getestete
  `cmk`-Skripte ersetzt.
- **Erster Boot (Task 16):** `sshd -t` scheiterte am fehlenden `/run/sshd`
  (Socket-Aktivierung), die Einrichtung brach ab; auf ops verdeckt, weil nur der
  letzte `runcmd`-Exit-Code zählte → behoben, Regressionstest, VMs neu erstellt.
- **Erster ops-Deploy:** cAdvisor wurde nie „healthy“, weil sein Health-Check
  `localhost` fragt, er aber nur auf der internen Adresse lauscht; der lokale Test
  hatte zufällig `127.0.0.1` als Adresse → Test auf `127.0.0.2` umgestellt.
- **Zweiter ops-Deploy:** Host-Audit lief eine Sekunde nach einem Loki-Neustart
  → der Deploy wartet jetzt auf „healthy“ nach jedem Neustart.
- **Plan vor der VM-Ersetzung:** die Portweiterleitung wäre nur „aktualisiert“
  worden (Skripte laufen nur beim Anlegen) → vor dem Apply erkannt und behoben.
- **Lokal:** F-03 einmal 15,44 s (> 15 s), danach unter Last gemessen; F-08
  `docker pause` wurde zunächst nie geheilt (Lücke im Autoscaler); D-03 erster
  Deploy brach an einem Zählfehler unter `set -e` ab — alle behoben und mit Tests
  abgesichert.
- **S-22 (09.12.):** der Regelsatz galt für keinen Branch, Pflicht-Checks waren
  nicht erzwungen → korrigiert, Wiederholung am 12.12. bestanden.
- **Container-Metriken (P-01):** Prometheus hatte keine einzige Container-Reihe,
  obwohl cAdvisor als erreichbar galt: Docker 29 legt auf frisch installierten
  VMs Images im containerd-Store ab, den cAdvisor v0.53 nicht lesen kann; auf den
  aktualisierten Laptops nie sichtbar. Im QEMU-Boot-Test reproduziert, mit
  cAdvisor v0.61.1 behoben (in der Cloud bestätigt), neuer Alarm
  `ContainerMetricsMissing`; Postmortem in `POSTMORTEM.md`.
- **Verfügbarkeits-SLI während des Stresstests:** freie, beitretbare Instanzen
  zählten als „nicht laufend“, weil der pausierte Autoscaler seine Metriken nicht
  mehr schrieb (von Hand gestartete Instanzen). Behoben (Metriken auch in der
  Pause, Test); der gemessene A-01-Wert bleibt trotzdem das Kriterium.
- **F-21, erster Versuch:** falsche VM-ID, der Fehler der API wurde vom Skript
  nicht ausgewertet; nicht gezählt, Skript prüft jetzt Antwort und `boot_id`.

## 5. Offene Punkte und Reflexion

**Offene Nachweise (Stand 12.12.)**
- S-03 ergänzend mit einem zweiten Laptop und dem echten Client.
- A-01:
  Verfügbarkeit von Go-live bis 13.12. 20:00 (Fenster ca. 1 Tag statt 7).
- Screenshots für die Präsentation (ntfy-Push, Grafana); P-01: Container-Werte
  unter Last und ein zweiter Laptop; GD-01: die Angriffs-Stunde des Teams auf Prod.
- K-01: Kosten von Stufe 2 messen, sobald die Plattform die Tage ab 11.12.
  abgerechnet hat (bis dahin geschätzt).
- D-02: ein Teammitglied führt „VM ersetzen“ und „DB-Passwort rotieren“ nur mit
  dem RUNBOOK durch.
- Aus der Cut-Liste doch erledigt: P-04, R-06, F-21 (ein statt drei Läufe).
- Hinweis S-15: 3 Schwachstellen „HIGH“ in glibc des Ubuntu-Basisimages, für die
  es ein Update gibt; ein Neubau auf dem aktuellen Basisimage behebt sie.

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
- Die Stufe 1 ist keine sofortige Rückfallebene mehr: ihre Wiederherstellung aus
  dem Template dauert ca. 5 min (RUNBOOK §13) und braucht 4 GB freien RAM.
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
