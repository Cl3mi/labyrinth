# Task 7 – Bericht: DB-Stack, Rollen, Migrationsjob, Backups

**Status:** DONE · Commit `c3598a6` auf `stufe2` (ein Commit, kein separater Tools-Commit) ·
`tests/check.sh stack` → ALL PASSED (RUN_ID `20261129T153415Z`, 30 Checks).

## Was umgesetzt wurde (Dateien)

**DB-Stack (`deploy/db/`)**
- `compose.yml` – Postgres `17.12-alpine@sha256:f9cf3e1f…` (derselbe Pin wie `tests/lib/container.sh`), Prod: `network_mode: host`, `listen_addresses=10.1.2.21,127.0.0.1`, `max_connections=40`, `shared_buffers=128MB`, `password_encryption=scram-sha-256`, `hba_file` gemountet, Daten `/srv/data/postgres`, uid 70, `read_only` + tmpfs, `cap_drop ALL`, `no-new-privileges`, `mem_limit 512m`, Healthcheck `pg_isready -h 127.0.0.1 -U labyrinth_monitor -d postgres` (keine Auth-Fehler im Log), `container_name ${DB_CONTAINER:-labyrinth-postgres}`. Superuser-Initialpasswort = `POSTGRES_PASSWORD_FILE=/proc/sys/kernel/random/uuid` (zufällig), danach von `01-roles.sh` auf NULL gesetzt → Superuser nur per `docker exec` (peer).
- Pfade als `../db/...`: Compose löst relative Pfade gegen das Verzeichnis der **ersten** Datei auf; so stimmen sie sowohl allein (Prod) als auch hinter `deploy/app/compose.yml` (Staging/Laptop).
- `compose.staging.yml` – `network_mode` zurückgesetzt, Netz `labyrinth` (IP aus `.128/25`), kein Port, Staging-`pg_hba`.
- `pg_hba.conf` (Prod: app von `10.1.2.20/32`, owner + monitor von `127.0.0.1/32`, Rest `reject`), **`pg_hba.staging.conf`** (zusätzliche Datei, nicht in der Brief-Liste: `samenet` braucht eine eigene Datei, eine gemeinsame würde in Prod das ganze /24 öffnen).
- `init/01-roles.sh` – Rollen owner/app/monitor (`pg_monitor`), DB `labyrinth` OWNER owner, `REVOKE ALL ON DATABASE … FROM PUBLIC`, Schema `public` gehört owner, `USAGE` für app+monitor, `ALTER DEFAULT PRIVILEGES … GRANT SELECT, INSERT, UPDATE, DELETE ON TABLES TO labyrinth_app` (+ `USAGE, SELECT ON SEQUENCES`, zukunftssicher). Passwörter über psql `\getenv` (nie in argv, nie ausgegeben).
- `lib.sh` (zusätzlich) – gemeinsame Helfer: `load_env` (Env, sonst gerenderte `.env`; nennt nur fehlende Schlüssel), `check_backup_env` (Host-`BACKUP_ENV` muss zum Argument passen), `owner_exec` (Passwort via `PGPASSWORD`-Env, `docker exec -e PGPASSWORD`), `s3` (AWS CLI nativ oder Image `amazon/aws-cli:2.42.0@sha256:a731f68f…`, Retries für 503 SlowDown), `wait_db`.
- `migrate.sh <env>` – `flyway/flyway:11.7.2-alpine@sha256:a493a5ef…` (flyway-core 11.7.2 laut `mvn25 dependency:tree`), `FLYWAY_PASSWORD` per Env, `--network container:<pg>` → `127.0.0.1` (in allen Envs von `pg_hba` erlaubt), `-skipCheckForUpdate` (sonst fragt Flyway online nach Updates), danach `REVOKE ALL ON flyway_schema_history FROM labyrinth_app`. Migrationen aus `<db>/migrations` (Kopie durch deploy.sh) bzw. im Checkout aus `Labyrinth.Server/src/main/resources/db/migration`.
- `maintenance.sql` – eine Transaktion, Regel 1 (IN_GAME > 24 h nach Snapshot bzw. Start → ABORTED, `ended_at` = letzter Zeitpunkt, Snapshot gelöscht), Regel 2 (nur `FINISHED`/`ABORTED`, `ended_at` > 90 d → Snapshot, Results, Game gelöscht); Ausgabe `maintenance: aborted_stale_snapshot=N aborted_without_snapshot=N deleted_expired=N`.
- `backup/backup.sh <env>` – Schritte 0–6 wie im Brief; zusätzlich Abbruch, wenn das Dump-TOC keine `TABLE public game` hat; Metriken atomar nach `labyrinth_backup_<env>.prom`; bricht mit klarer Meldung ab, wenn `age.pub` fehlt.
- `backup/prune.sh <env>` – Versionen und Delete-Marker > `PRUNE_DAYS` (14) per Version-ID, AccessDenied wird als `refused …` geloggt (Exit 0), **neueste Backup-Version wird immer behalten** (Zusatz: ein kaputter Backup-Job leert sonst nach 14 Tagen den Bucket).
- `backup/restore.sh <env> -` – `pg_restore --clean --if-exists --single-transaction` als owner von stdin.
- `backup/labyrinth-backup.{service,timer}`, `labyrinth-prune.timer` und **`labyrinth-prune.service`** (zusätzlich: ein Timer braucht eine Service-Unit). 03:00 bzw. So 04:00 `Europe/Vienna`, `Persistent=true`, `EnvironmentFile=/home/deploy/labyrinth/db/.env`, `ExecStart=… ${BACKUP_ENV}`, `RequiresMountsFor=/srv/data` (Backup). `systemd-analyze calendar` ok.
- **`age.pub` bewusst nicht committet** (Ruling).

**Tools:** `tools/restore_from_laptop.sh` (download → `age -d` vollständig in ein 0700-Tempdir → erst dann `ssh -o BatchMode=yes <host> 'sudo -u deploy /home/deploy/labyrinth/db/backup/restore.sh <env> -'`; `RESTORE_SSH`/`REMOTE_RESTORE` überschreibbar), `tools/db_fingerprint.sql` (TimeZone/DateStyle fixiert; `table|count|md5`, `game_snapshot` nur gezählt).

**Lokaler Stack:** `deploy/local/compose.override.yml` – Postgres-Override (Named Volume `pgdata`, 256m), Games ohne H2/Flyway (nutzen jetzt Postgres als `labyrinth_app`, `SPRING_FLYWAY_ENABLED=false` aus der Basis), `depends_on: postgres: service_healthy`. README angepasst.

**Tests:** `tests/db/test_roles.sh`, `tests/db/test_maintenance.sh`, `tests/backup/test_backup.sh`, Helfer `tests/lib/dbstack.sh`, `tests/db/compose.test.yml` (tmpfs-Daten, Netz `s2t-<p>-net`), `tests/backup/pipe_ssh.sh` (ssh-Ersatz, protokolliert Aufrufe). Die Tests nutzen die echten `deploy/db`-Compose-Dateien.
**Level/Collector:** `tests/levels/stack.sh` (Config/Audit für db prod/staging/lokal, `stack-db-migration-job`, DB-Assertion nach jedem `--game`, drei DB-Tests), `tests/debug/collect.sh` (versucht `-U postgres` vor `-U labyrinth`; Muster `s2t-*-pg` erfasst `s2t-stack-pg`, `s2t-db{r,m,b}-pg`), `tests/levels/unit.sh` (shellcheck jetzt auch über `deploy/` und `tools/`), `tests/security/test_compose_audit.py` (lokaler Dateisatz inkl. DB-Dateien, plus DB prod/staging).
**Tools:** `tests/lib/tools.sh` – `aws`, `age`, `age-keygen`; `tests/lib/age.Dockerfile`.

## age-Image-Wahl
Es gibt kein offizielles age-Image (der Autor liefert nur Release-Binaries). Gewählt: lokal gebautes `labyrinth-age:1.3.2-r1` aus Alpines **signiertem** Paket `age=1.3.2-r1` (vom Distro aus den Quellen gebaut, Signatur von apk geprüft) auf `alpine:3.24.4@sha256:f59abe65…`, `USER 65534`. Versionspin → eine neue Alpine-Revision lässt den Build scheitern statt still zu wechseln. Laufzeit: `--network none`, `--read-only`, `cap_drop ALL`, nur Repo und das Verzeichnis der `-i`/`-R`-Datei read-only gemountet; Ausgabe nur über stdout. hadolint sauber. Die VMs bekommen natives age per cloud-init.

## RED → GREEN
- **RED** (vor der Implementierung, alle drei Tests): `test_roles`/`test_maintenance` → `open …/deploy/db/compose.yml: no such file or directory`, exit 1; `test_backup` → `expected AWS CLI image in deploy/db/lib.sh … actual []`, exit 1. Danach keine Container übrig.
- **Unterwegs rot und gefixt:** `prune.sh` (1) JMESPath-Liste eine Ebene zu flach; (2) `what="…$([ … ] && echo …)"` beendete das Skript still über `set -e`; (3) `"V"` ist in JMESPath ein Feldname, kein Literal → Backtick-Literal. `dbs_down` scheiterte still ohne Passwort-Variablen (Compose-Interpolation) → jetzt `down` nur per Projektname. Ein veralteter Audit-Aufruf (App + Override ohne DB-Dateien) und der passende Unit-Test wurden auf den echten Dateisatz umgestellt.
- **GREEN:** einzeln (test_maintenance 5 s, test_roles 30 s, test_backup 63 s), dann zweimal `tests/check.sh stack` komplett grün (20261129T152911Z und 20261129T153415Z; die Evidenz stammt aus dem zweiten Lauf, nachdem eine Ausgabezeile für den ABORTED-Status ergänzt wurde).

## Ergebnisse R-07 / R-08 / R-02 (lokal) / S-18
INDEX-Einträge vor den Läufen geschrieben; Ergebniszeilen danach ergänzt.
- **R-07 PASS** (`2026-11-29_R-07.txt`): Lauf 1 `1/1/2`, alle 7 Zeilen wie erwartet; Lauf 2 `0/0/0`, Checksummen gleich. **Negativkontrolle erkannt** (Statusfilter der 90-Tage-Regel entfernt → Guard-Spiel gelöscht). Hinweis: Damit die Negativkontrolle überhaupt etwas zeigen kann, gibt es eine zusätzliche Seed-Zeile „guard“ (IN_GAME mit frischem Snapshot und `ended_at` vor 100 d; der Server schreibt so etwas nie). Ohne diese Zeile wäre der Statusfilter mit den Katalog-Seeds nicht beobachtbar, weil laufende Spiele `ended_at = NULL` haben. So steht es im INDEX.
- **R-08 PASS** (`2026-11-29_R-08.txt`): TOC hat `TABLE public game_snapshot`, kein `TABLE DATA` dafür; nach dem Restore 0 Snapshots; der Server mit `LABYRINTH_INSTANCE_ID=local-r08` loggt `Marking orphaned game 0c7398b2-b305-2b0a-7a06-1e30871c4be4 as aborted`, der Status ist `ABORTED` (aus `JdbcGameRecorder.findAndAbortRunningGames`: IN_GAME ohne Snapshot → abort). **Negativkontrolle erkannt** (Dump ohne Exclude hat den `TABLE DATA`-Eintrag).
- **R-02 lokal PASS** (`2026-11-29_R-02-local.txt`): Fingerprints gleich nach Drop von `player_result` und Restore über `restore_from_laptop.sh latest` (ssh durch Pipe ersetzt). **Negativkontrolle erkannt:** 1 Byte gekippt → age verweigert, kein ssh-Aufruf, DB unverändert. Ohne `age.pub` → klare Fehlermeldung, kein Upload. Leere DB → Exit 1, Metrikdatei byte-identisch, keine neue Objektversion. 0 Treffer für DB-Passwörter, S3-Secret und `AGE-SECRET-KEY` in Testausgabe, Postgres-, RustFS- und Game-Logs und Metrikdatei.
- **S-18 lokal PASS** (`2026-11-29_S-18.txt`): RustFS 1.0.7 setzt COMPLIANCE durch. Version-Delete mit und ohne `--bypass-governance-retention` → AccessDenied, Plain-Delete → Delete-Marker, die Version bleibt; `prune.sh` mit `PRUNE_DAYS=0` loggt `refused`, Exit 0. **Negativkontrolle erkannt:** im GOVERNANCE-Bucket geht der Bypass-Delete durch. Ein Spike vorab (14:57Z) zeigte dasselbe, die Task ist also **nicht BLOCKED**.

**Round-Trip-Fingerprints** (Lauf 20261129T153415Z, vorher = nachher):
```
game|4|7c254030f92f73ac91ff66f12a9af0fa
player_result|9|cd9503e576abbde1bf39e07797e4c230
game_snapshot|1|   →   game_snapshot|0|
```
(Der `game`-Hash ändert sich von Lauf zu Lauf, weil die Seed-Zeitstempel relativ zu `now()` sind; innerhalb eines Laufs ist er gleich.)

## Stack-Level-Zeit
Stack-Checks zusammen **151 s** (Budget 8 min): compose-config 1, migration-job 5, up 16, smoke 1, game 21, lobby 1, limit 1, metric 3, access-log 0, db-roles 34, maintenance 4, backup 64. Die ganze Kette unit→image→stack dauerte 3 min 55 s.

## Self-Review
- Brief-Werte geprüft: Postgres 17.x per Digest, scram, 40/128MB, Prod-Host-Netz und `listen_addresses`, Staging ohne Port mit `samenet`, `pg_hba` wie spezifiziert, Rollen und Default Privileges wörtlich, `migrate.sh` (FLYWAY_PASSWORD, owner, Exit ≠ 0), `backup.sh` 0–6, Key-Format `YYYY-MM-DDTHHMMZ.dump.age`, `prune`/`restore`/Laptop-Skript, Fingerprint-SQL. shellcheck über 23 Dateien sauber, gitleaks über alle neuen Dateien und die Evidenz: „no leaks found“. Der Scrub auf `10.98.x.x`, Spielernamen und age-Keys war ebenfalls sauber.
- Passwörter nur über Env oder `.env`, `PGPASSWORD`/`FLYWAY_PASSWORD` als Env-Präfix (nie in argv); Rollen-SQL über `\getenv`.
- Keine Planungsdoku-Zitate in Dateien oder in der Commit-Message.

## Bedenken / Hinweise für spätere Tasks
1. **`render_env.py` db-Rolle, `VM_IP`:** liefert für prod `10.1.2.20` (internal_ip = app-prod), und der Unit-Test aus Task 6 pinnt das. Für db-prod wäre `10.1.2.21` richtig. Mein Compose nutzt bewusst das Literal `10.1.2.21` (passend zu `pg_hba.conf`), aber Task 8 (node-exporter `${VM_IP}:9100` auf db-prod) bekäme die falsche Adresse. **Bitte im Plan nachziehen.**
2. **`DB_MONITOR_PASSWORD`** gibt es in `render_env` und in den GitHub-Secrets noch nicht. Ohne das Secret hat `labyrinth_monitor` kein Passwort und kann sich nicht anmelden. `01-roles.sh` läuft nur bei leerem Datenverzeichnis, deshalb braucht Task 9 das Secret plus `ALTER ROLE labyrinth_monitor PASSWORD …` (RUNBOOK). Dasselbe gilt für Passwort-Rotation (D-02).
3. Die Init-Passwörter stehen dauerhaft in der Container-Umgebung (`docker inspect`, nur Docker-Gruppe bzw. root). Das ist wie bei `POSTGRES_PASSWORD` sonst auch; die Alternative wären Compose-Secrets aus Dateien.
4. **Prod-Form nur konfigurationsgeprüft:** Host-Netz, `listen_addresses=10.1.2.21`, Prod-`pg_hba` und `--network container:` bei einem Host-Netz-Container laufen lokal nicht (Laptop hat kein 10.1.2.21). Erster echter Lauf in Task 12 (B-03) oder 17/18. Ist 10.1.2.21 beim Docker-Start noch nicht da, beendet sich Postgres und `restart: unless-stopped` startet ihn neu.
5. **1-KiB-Guard nicht direkt getestet:** Eine leere DB scheitert schon am Cleanup-Schritt (Tabelle `game` fehlt), noch vor dem Dump. Exit ≠ 0, Metrik unverändert, kein Upload: das Testkriterium ist erfüllt, nur über den früheren Schritt. Der 1-KiB- und der TOC-Check bleiben als Absicherung.
6. **Pfade, die Task 12/13 erfüllen müssen:** Stack unter `/home/deploy/labyrinth/db` (Units, `REMOTE_RESTORE`-Default), Migrationen unter `…/db/migrations`, `.env` 0600 dort, `/srv/data/postgres` 0700 Owner uid 70, `/var/lib/node_exporter/textfile` für `deploy` beschreibbar, `deploy` in der Docker-Gruppe, `sudo -u deploy` für Teamnutzer, natives `age` auf den DB-Hosts.
7. Ein Restore setzt Tabellen neu auf, während Spiele schreiben könnten. Im Drill (RUNBOOK, Task 17) die Game-Container vorher stoppen oder in Kauf nehmen, dass in diesem Fenster Schreibzugriffe fehlschlagen.
8. Klartext-Dump liegt kurz im privaten Tempdir (PrivateTmp, umask 077) auf dem DB-Host bzw. Laptop und wird beim Exit gelöscht.
9. Abweichungen von der Dateiliste: zusätzlich `deploy/db/lib.sh`, `pg_hba.staging.conf`, `labyrinth-prune.service`, `tests/lib/dbstack.sh`, `tests/db/compose.test.yml`, `tests/backup/pipe_ssh.sh`, `tests/lib/age.Dockerfile`; `age.pub` fehlt per Ruling.

## Werte für „Global Constraints“ (vom Controller einzutragen)
- Flyway-Image `flyway/flyway:11.7.2-alpine@sha256:a493a5ef0700f6d1ef4f7b83320f79601071b20749c2eca1d73dd2e352948656` (flyway-core 11.7.2).
- AWS CLI `amazon/aws-cli:2.42.0@sha256:a731f68fd7e3a3d084e5936b8213042fe4efc67d4ee89d6415f04d0e88036948` (in `tests/lib/tools.sh` und `deploy/db/lib.sh`, der Test prüft Gleichheit).
- RustFS (nur Test) `rustfs/rustfs:1.0.7@sha256:69bd3c4d8d79b74723bfd68c9fbd9085155d4d4b44a5a136d87502f3075cc68c`; age `1.3.2` (Alpine `age=1.3.2-r1`, `alpine:3.24.4@sha256:f59abe65…`).
- Postgres-Container heißt `labyrinth-postgres` (`DB_CONTAINER`), DB-Stack-Pfad `/home/deploy/labyrinth/db`.

## Manuelle Schritte offen
- **Team-age-Schlüsselpaar** offline erzeugen (`age-keygen`), privaten Schlüssel in den Passwortmanager, nur die Zeile `# public key: age1…` als `deploy/db/backup/age.pub` committen. Bis dahin bricht `backup.sh` absichtlich mit „age.pub missing“ ab.
- Echter Bucket `team02-backups` (Object Lock COMPLIANCE 14 d) und S18/R-02/R-03 gegen `s3.cloud.dibse.at` in Task 17, ohne Kontakt in dieser Task.
- `DB_MONITOR_PASSWORD` als Environment-Secret (siehe Bedenken 2).
- Ein Teammitglied reproduziert den Restore-Drill (laut INDEX-Regel).

---

# Fix-Runde 1 (Review-Punkte)

**Commit:** `c266980` (separat, auf `c3598a6`). **Build-Loop:** `tests/check.sh stack` → ALL PASSED (RUN_ID `20261129T154843Z`, 30 Checks, 15:48:43Z–15:53:08Z, Kette 4 min 25 s; Stack-Checks 178 s, davon `stack-game-traefik` 61 s, normale Streuung der KI-Züge).

1. **db-Rolle `VM_IP` (wichtig):** In `deploy/envs/*.json` gibt es jetzt `db_vm_ip` (prod `10.1.2.21`, staging `10.1.2.30`, die DB teilt sich die Staging-VM; local `127.0.0.1`, gleich wie `VM_IP` der App, also widerspruchsfrei im kombinierten lokalen Env-File). `_db()` in `render_env.py` nutzt diesen Wert. `test_render_env.py` erwartet prod `10.1.2.21` und hat einen neuen Test für staging `10.1.2.30`.
   `python3 -m unittest discover -s deploy/scripts` → `Ran 21 tests … OK`.
2. **Passwörter nicht in docker-argv:** In `tests/lib/container.sh` werden `POSTGRES_PASSWORD`, `SPRING_DATASOURCE_PASSWORD` und `SPRING_FLYWAY_PASSWORD` jetzt als Env-Präfix gesetzt und als `-e NAME` ohne Wert übergeben. Eine Suche nach `-e …(PASSWORD|SECRET|_KEY)…=` über `tests deploy tools` findet danach nichts mehr. Die Task-7-Aufrufer setzen `CT_PG_PASSWORD` nur als Shell-Variable; alles andere (`PGPASSWORD`, `FLYWAY_PASSWORD`, RustFS-Keys) lief schon vorher über den Namen.
3. **Fail-closed-Datenmount:** `deploy/db/compose.yml` nutzt jetzt Long-Syntax `type: bind`, `source: /srv/data/postgres`, `bind: {create_host_path: false}`. Geprüft:
   - `config` für prod rendert `{'type': 'bind', 'source': '/srv/data/postgres', …, 'bind': {'create_host_path': False}}`;
   - lokal ersetzt das Named Volume `pgdata` den Mount (gleiches Ziel), staging rendert `config -q ok`;
   - `docker compose -f deploy/db/compose.yml create postgres` auf dem Laptop (ohne `/srv/data`) → `invalid mount config for type "bind": bind source path does not exist: /srv/data/postgres`, kein Container, kein Verzeichnis angelegt.
4. **Größen-Guard abgedeckt:** `MIN_DUMP_BYTES=${MIN_DUMP_BYTES:-1024}` (numerisch validiert). Neuer Abschnitt in `test_backup.sh` mit `MIN_DUMP_BYTES=1000000000`:
   ```
   == dump size guard: a dump below MIN_DUMP_BYTES is not uploaded
   backup local: maintenance: aborted_stale_snapshot=0 aborted_without_snapshot=0 deleted_expired=0
   backup local: ERROR: dump is only 10199 bytes (< 1000000000), not uploading
   size guard: exit 1, metric unchanged, nothing uploaded
   ```
   (Metrikdatei per sha256 unverändert, Anzahl der Objektversionen unverändert.) Damit ist das frühere Bedenken 5 erledigt.

`DB_MONITOR_PASSWORD` bleibt wie angewiesen bei Task 9. shellcheck ist über alle 23 Shell-Dateien sauber, und nach dem Lauf sind keine `s2t-`-Container übrig. Die Evidenzdateien von R-02/R-07/R-08/S-18 bleiben unverändert: Die Fixes ändern nichts an deren Ergebnissen, und der neue Guard-Abschnitt steht im `check.log` des Laufs `20261129T154843Z`.
