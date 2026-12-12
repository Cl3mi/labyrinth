# Verzeichnis der Verarbeitungstätigkeiten – Labyrinth Stufe 2 (Team 02)

**Stand 12.12.2026**, nach dem Prod-Go-live (12.12., 15:50 UTC). Stellen mit
`TODO` sind vom Team zu entscheiden. Grundlage
ist das Dateninventar des Designs (Entscheidung D12, Backups D6); hier steht es
vollständig, damit dieses Dokument für sich allein lesbar ist.

## 1. Verantwortliche und Zweck

| | |
|---|---|
| Verantwortlich | Team 02, Cloud Application Project WS 2026/27, MCI Master DiBSE (Mitglieder: `HANDOVER.md` → "Team") |
| Kontakt | TODO: eine Ansprechperson des Teams für Datenschutzfragen festlegen |
| System | Spieleserver „Das Verrückte Labyrinth“, Stufe 2: Container auf CloudStack-VMs im Netz `team02-s2`, erreichbar nur über das NetBird-VPN der Lehrveranstaltung |
| Zweck | Spielbetrieb für die Clients der Gruppen, Betrieb und Fehlersuche, Nachweis der Projektziele |
| Rechtsgrundlage | TODO (Team prüfen): Vorschlag Art. 6 Abs. 1 lit. f DSGVO (berechtigtes Interesse am Betrieb des Spiels im Rahmen der Lehrveranstaltung). Spielernamen sind frei gewählt, es gibt keine Konten und keine Pflicht, einen echten Namen zu verwenden |

## 2. Grundsätze

- Es wird nur gespeichert, was der Spielbetrieb braucht, und nur so lange wie
  nötig (Lehrveranstaltung: „nur so lange wie erlaubt“).
- **Spielernamen werden nicht dauerhaft gespeichert.** Die Spalte
  `player_result.username` ist seit der Migration V3 entfernt; Namen stehen nur
  im Snapshot eines laufenden Spiels (für den Wiederanlauf) und werden am
  Spielende gelöscht.
- **Keine Client-IP-Adressen** werden gespeichert: das Traefik-Access-Log lässt
  `ClientHost` und `ClientAddr` weg; Logs werden vor dem Versand maskiert.
- Benachrichtigungen (ntfy.sh) enthalten nur Alarmname, Schwere, Umgebung und
  Instanz, keine personenbezogenen Daten.

## 3. Dateninventar

| Daten | Ort | Zweck | Personenbezug | Speicherdauer |
|---|---|---|---|---|
| Laufendes Spiel: Spielbrett, lose Karte, Positionen, Schätze, Zug, Timer | Postgres, Tabelle `game_snapshot`, nach jeder Änderung neu geschrieben | Spiel nach einem Absturz fortsetzen (Wiederherstellung beim Start, wenn jünger als 120 s) | nein | bis Spielende oder Abbruch; nächtliche Bereinigung nach 24 h, falls die Instanz nie zurückkommt |
| Spieler eines laufenden Spiels: Name, Farbe, Reconnect-Token | derselbe Snapshot | Wiederverbindung des Clients | **Name: ja**; das Token gilt nur für dieses Spiel | wie oben |
| Lobby vor `START_GAME` | nur Arbeitsspeicher des Servers | – | Name, nur flüchtig | **nicht gespeichert** |
| Beendete und abgebrochene Spiele, Platzierungen (`game`, `player_result`) | Postgres | Betriebsstatistik (gespielte und abgebrochene Spiele), echte Daten für den Restore-Test | nein: kein Name seit V3, Spieler-IDs sind pro Verbindung zufällig, keine IP | **90 Tage** (nächtliche Bereinigung) |
| Backups (Dumps) | S3 `team02-backups/<env>/`, mit age verschlüsselt | Wiederherstellung | nein: Snapshot-Zeilen sind ausgeschlossen | **14 Tage**, durch Object Lock (Compliance) gesperrt, danach gelöscht |
| Volume-Snapshots der Datenbank-Volumes | CloudStack | ganzes Volume wiederherstellen | kann ein um 03:30 laufendes Spiel (mit Namen) enthalten | 7 Tage, löschbar |
| Logs der Container | Docker-JSON-Dateien auf der VM; Loki auf ops | Betrieb, Fehlersuche | Namen werden vor dem Versand an Loki maskiert, keine IPs; **die lokalen Docker-Logs können Namen enthalten**, bis sie rotieren | Docker: max. 30 MB je Container (3 × 10 MB); Loki: 7 Tage |
| Metriken | Prometheus auf ops | Betrieb, SLO-Messung | nein | 15 Tage (plus Größenlimit) |
| Alarme | ntfy.sh (privates Topic) | Benachrichtigung des Teams | nein | beim Dienst ntfy.sh, TODO: Aufbewahrung laut ntfy.sh nachsehen |

## 4. Löschung und Bereinigung im Detail

- **Nächtlich um 03:00 (Europe/Vienna)**, vor dem Backup, auf der Datenbank-VM
  (`deploy/db/maintenance.sql`):
  - Spiele im Zustand `IN_GAME`, deren Snapshot (oder ohne Snapshot: deren Start)
    älter als 24 h ist, werden `ABORTED`, ihr Snapshot wird gelöscht;
  - `FINISHED`- und `ABORTED`-Spiele mit `ended_at` älter als 90 Tage werden mit
    ihren `player_result`-Zeilen gelöscht.
  Weil die Bereinigung vor dem Dump läuft, kommt keine abgelaufene Zeile in ein
  neues Backup. Nachweis: Test R-07 (`evidence/INDEX.md`).
- **Backups** werden ohne die Zeilen von `game_snapshot` erstellt (Nachweis R-08).
  Nach 14 Tagen endet die Sperre, `prune.sh` löscht die Versionen wöchentlich.
- **Snapshots** eines Spiels werden am Spielende oder beim Abbruch gelöscht.

## 5. Empfänger und Orte

| Empfänger | Was | Warum |
|---|---|---|
| CloudStack-Plattform der Lehrveranstaltung (cloud.dibse.at, S3 s3.cloud.dibse.at) | VMs, Volumes, Snapshots, verschlüsselte Backups, verschlüsselter OpenTofu-State | Betrieb; TODO: Standort der Plattform eintragen |
| GitHub (Repository `Cl3mi/labyrinth`, Actions, Container-Registry ghcr.io) | Code, Image, Deploy-Logs ohne Secrets; keine Spielerdaten | Build und Auslieferung |
| ntfy.sh | Alarmtexte ohne Personenbezug | Benachrichtigung |
| Lobby der Lehrveranstaltung (mgmt.dvl.spalx.dev) | Servername, Adresse, Status, Spielerzahl unserer Instanzen | Spielvermittlung (gemeinsamer Dienst aller Gruppen) |

Niemand außerhalb des Teams hat Zugriff auf Datenbank, Logs oder Backups; der
Schlüssel zum Entschlüsseln der Backups liegt nur bei den Teammitgliedern, nie
auf einer VM.

## 6. Wiederherstellungsziele (was bei einem Ausfall verloren geht)

| Daten | Maximaler Verlust | Wieder da nach | Mechanismus | Test |
|---|---|---|---|---|
| Laufendes Spiel | die letzte Änderung; nur wenn der Server innerhalb von 120 s zurück ist (Clients versuchen es etwa 15 s) | < 12 s | Snapshot, Wiederherstellung beim Start | ST-00, F-01 |
| Ergebnisse | 24 h | < 30 min | nächtliches Backup, Restore vom Laptop | R-02, R-03 |
| Ganzes Datenbank-Volume | 24 h | nicht gemessen (R-06 gestrichen, Cut-Liste) | Volume-Snapshot | R-06 |
| Datenbank ausgefallen | Spiele laufen weiter, werden aber in der Zeit weder gespeichert noch wiederherstellbar | sobald Postgres zurück ist | – | F-02, F-03 |

**Was ein Spieler nach einem Serverneustart in der Lobby sieht (F-12):** die Lobby
wird nicht gespeichert. Der Client meldet sich mit seinem alten Token, der Server
kennt es nicht mehr und antwortet `PLAYER_NOT_FOUND`; die Spieler treten mit
ihrem Namen neu bei. Es ist noch kein Zug gespielt, also geht nichts Wertvolles
verloren.

## 7. Technische und organisatorische Maßnahmen (kurz)

- Netz: Zugang nur aus dem VPN (`10.98.0.0/16`), nur die nötigen Ports; die
  Datenbank ist nur von app-prod erreichbar (ufw und `pg_hba`).
- Zugriff: persönliche SSH-Keys, kein Passwort-Login; persönliche Grafana-Konten.
- Datenbank: getrennte Rollen; die Spielcontainer dürfen nur Zeilen lesen und
  schreiben, keine Tabellen ändern.
- Secrets nur als GitHub-Environment-Secrets bzw. im passwortgeschützten
  Team-Speicher, nie im Repository; geprüft durch Secret-Scanning und gitleaks.
- Backups mit age verschlüsselt, Object Lock gegen Löschen.
- Nachweise: G-01 (keine Namen und keine VPN-Adressen in Loki), G-02 (keine
  Namensspalte), R-07, R-08 (`evidence/INDEX.md`). G-01 und G-02 auf Prod am
  12.12. bestanden: nach einem Spiel mit „Alice“ und „Bob“ 0 Treffer in Loki,
  keine Spalte `username` in `player_result`.

## 8. Bekannte Restrisiken

- Ein Zeilenumbruch in einem Spielernamen kann nicht maskiert werden.
- Die Maskierung hängt vom Standard-Logformat von Spring Boot ab.
- Lokale Docker-Logs (bis 30 MB je Container) können Namen enthalten, bis sie
  rotieren.
- Ein Volume-Snapshot kann ein laufendes Spiel mit Namen bis zu 7 Tage enthalten.
