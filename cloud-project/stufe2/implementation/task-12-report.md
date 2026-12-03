# Task 12 – Bericht: Infrastructure as code

Status: **DONE_WITH_CONCERNS**. Commit `df86743` auf `stufe2` (Basis 3fa8d4a), nicht gepusht.
Es gab keinen Cloud-Kontakt: kein cmk, kein SSH zu Cloud-Hosts, kein tofu gegen das echte Backend und keine S3-Aufrufe.

## Was gebaut wurde
- **`infra/`** (OpenTofu ≥ 1.10, Provider `cloudstack/cloudstack` = 0.7.0, Lock-Datei committet):
  - `versions`, `backend` (s3 + use_lockfile + path-style + pbkdf2/aes_gcm, enforced für state und plan), `providers` (Credentials nur über env), `variables`, `locals`.
  - `network` (`source_nat_ip = true`, prevent_destroy), `volumes` (d1.10/d1.20, attach, prevent_destroy) und `snapshots` (DAILY 30:03 Europe/Vienna, 7 behalten, für app-staging und db-prod).
  - `vms`: for_each, `enable_prod`, feste IPs, expunge, `terraform_data.user_data` = sha256, `replace_triggered_by`, `ignore_changes=[user_data]`. Preconditions schlagen fehl, wenn Team- oder Deploy-Keys fehlen oder Namen ungültig sind.
  - `firewall`/`portforward`: managed, 10.98.0.0/16; Prod als ein Range-Forward. Die Forwards existieren nur zusammen mit ihrer VM, und die Firewall öffnet genau die geforwardeten Ports.
  - `outputs`: `public_ip`, `network_id`, `vm_ips`.
- **`infra/cloud-init/`** ist ein **Modul** (main.tf + app/db/ops.yaml.tftpl + setup.sh, prepare-data.sh, install-runner.sh, docker-apt-key.asc). Root und Boot-Tests rendern über dasselbe Modul.
  - Users: Team-User mit sudo und nur Key-Login, `deploy` mit `from=`-Optionen und Gruppe docker, `runner` auf ops ohne docker und ohne sudo. Kein Default-User `ubuntu`.
  - SSH: sshd-Drop-in 10-team02.conf und `ssh_pwauth: false`.
  - Docker CE 29.* per apt-Pin, compose-Plugin; daemon.json mit json-file 10m×3, `tag={{.Name}}` und live-restore.
  - ufw: default deny, wird vor den Regeln aktiviert (fail-closed). Die Regeln werden aus `deploy/envs/*.json` abgeleitet (Ports, cadvisor, alloy).
  - Swap 1 GB auf ops, db-prod und staging; unattended-upgrades; age.
  - rootfs-Metrics-Timer: die Dateien aus deploy/agents, der Skriptpfad unter `/home/deploy/labyrinth/agents`.
  - Verzeichnisse: textfile-Dir (deploy), `/etc/labyrinth` und `/opt/labyrinth/autoscaler` (deploy, app-VMs), dazu die Bind-Mount-Dirs auf /srv/data mit den Owners der Container. Auf ops gehört dazu `alertmanager-secret` mit 0700.
  - Runner 2.338.2 wird per sha256 geprüft und ist nicht registriert.
- **Fail-closed-Datenvolume:**
  - `team02-data.service` ruft `prepare-data.sh` auf und versucht es alle 15 s erneut, unbegrenzt. Nach Erfolg startet es docker.
  - `docker.service` hat das Drop-in `RequiresMountsFor=/srv/data` + `ConditionPathIsMountPoint=/srv/data`.
  - prepare-data: Label vorhanden → mounten. Sonst wird genau eine leere, feste Disk ≥ 1 GiB ohne Signatur formatiert und der Marker geschrieben. Ein fremder Marker wird abgelehnt. Ohne Disk → exit 1. Danach fstab mit nofail und die Verzeichnisse.
  - Hintergrund: CloudStack hängt das Volume nach einem VM-Replace erst nach dem Boot an. Der Retry fängt das ab (in F-10 per Hot-Plug getestet).
- **`infra/scripts/`**:
  - `plan_guard.sh`: Python über `tofu show -json`; `.json` wird direkt gelesen; exit 0/1/2.
  - `stage1_snapshot.sh`: nur cmk-list-Aufrufe, `--normalize`-Modus, **nicht ausgeführt**.
  - `test_plan_guard.sh`: 15 Fälle.
  - `test_stage1_snapshot.sh`: Normalisierung auf handgemachten JSONs.
  - 5 Fixtures.
- **`tools/stage1-ids.txt`**: die Stage-1-IDs, bewusst außerhalb von infra/ und deploy/.
- **Tests und Tools:**
  - `tests/boot/boot_local.sh`: rendern, cloud-localds, QEMU/KVM; `--stop` und `--attach-data` per QEMU-Monitor-Hot-Plug.
  - `tests/boot/assert_host.sh`: rund 35 Checks mit unabhängig ausgeschriebenen Erwartungswerten.
  - `tests/boot/staging_game.sh`: B-04.
  - `tests/levels/boot.sh`: B-01..B-04 und F-10, schreibt die Evidence.
  - `tests/levels/unit.sh`: +tofu, plan-guard, stage1-snapshot, stage1-id-check; shellcheck umfasst jetzt auch infra/.
  - `tests/lib/tools.sh`: `tofu`, `qemu-img`, `cloud-localds`, `qemu_vm_start/stop`, native-first.
  - `tests/lib/qemu.Dockerfile`.
- **Doku:** `infra/README.md`, `team-keys/README.md` und `deploy-keys/README.md`. Echte Keys gab es im Repo keine. Evidence B-01..B-04 und F-10 sind auf 2026-12-02 datiert; INDEX-Einträge (vor dem Lauf geschrieben) mit Ergebnissen; 7 CHANGELOG-Zeilen.

## TDD rot/grün
- `tofu test` vor den .tf-Dateien: **rot**, `Reference to undeclared resource cloudstack_snapshot_policy.data …` (0 passed, 1 failed). Danach **grün**: 3 passed.
- Zwischenrot `prod_enabled` mit `command = apply`: prevent_destroy blockiert das Cleanup des Testlaufs. Umgestellt auf `command = plan`, denn der Mock liefert die IDs auch im Plan.
- Zwischenrot: die user_data trafen den Regex (das Wort "password" in einem Template-Kommentar). Der Kommentar wurde umformuliert.
- ufw-Port-Assertion nach dem B-04-Fehler (`9182:9182`) **zuerst rot** (prod_enabled fail), nach dem Fix in main.tf grün.
- Mutation: `vpn_cidr = "0.0.0.0/0"` → `tofu test` rot ("every firewall rule must have cidr_list [10.98.0.0/16]"), zurückgesetzt → grün.
- `test_plan_guard.sh` vor `plan_guard.sh`: **rot** (exit 127, Skript fehlt). Danach grün: alle 15 Fälle ok (Fixtures 0, 1, 1, 1, 1, dazu ALLOW_DELETE, ALLOW_PROD_VM, forget, Disk-Replace, kaputtes JSON → 2).
- `test_stage1_snapshot.sh` wurde **nach** dem Skript geschrieben, also nicht test-first.

## Befehle und PASS-Zeilen
- `tests/check.sh unit` → `ALL PASSED (20261202T100804Z)`. Die neuen Zeilen: `PASS tofu 1s`, `PASS plan-guard 0s`, `PASS stage1-snapshot 0s`, `PASS stage1-id-check 0s`, `PASS shellcheck 23s`. Alle früheren Checks sind weiter grün.
- `tests/check.sh boot` → `ALL PASSED (20261202T095812Z)`:
  - `PASS boot-b01-ops 90s`
  - `PASS boot-b02-app 63s`
  - `PASS boot-b03-db 58s`
  - `PASS boot-f10-no-data-disk 141s`
  - `PASS boot-b04-staging-1g 207s`
  - Summe ≈ 9,3 min bei 20 min Budget.
- B-04: Spiel bis GAME_OVER in 42,9 s, 1 FINISHED-Zeile, Lobby-Eintrag „Team02 Staging #1“. **MemAvailable 409 MiB** von 961; game-1 213/300 MiB; Swap 24 MiB belegt; kein OOM.
- F-10: Ohne Disk ist docker inactive, die Condition schlägt fehl, kein /srv/data, kein Postgres, der Socket verweigert, der Service retried. Nach dem Hot-Plug läuft docker nach 16 s, und assert_host db ist PASS (2 von 2 Läufen).
- Fehlgeschlagene Läufe sind in der Evidence dokumentiert:
  - B-01 09:42Z: Skript während des Laufs editiert.
  - B-04 09:48Z: ufw-Regel `9182:9182`.
- gitleaks (v8.30.1) über infra, tests/boot, tests/levels, tools und evidence: keine Funde.

## Provider-Version und Source-NAT-Attribut
- `cloudstack/cloudstack` **0.7.0** (2026-09-21); OpenTofu-Image 1.13.10.
- Laut Schema aus `tofu providers schema` und `resource_cloudstack_network.go`: `source_nat_ip` (bool, optional). Der Provider ruft nach dem Erstellen des Netzes `AssociateIpAddress(networkid)` auf und setzt die computed-Attribute **`source_nat_ip_id`** und **`source_nat_ip_address`**.
- Firewall und PF verwenden `source_nat_ip_id`, `public_ip` = `source_nat_ip_address`.
- Kein Fallback auf `cloudstack_ipaddress` nötig; es wird **1** öffentliche IP verbraucht.
- PF wird mit `openfirewall=false` angelegt (bestätigt).

## Abweichungen vom Brief
1. **ufw folgt dem Code statt der Liste:**
   - Die Game-Ports sind **zusätzlich von 10.1.2.10** offen: Blackbox-Probes und Remote-Checks gehen von ops auf `<vm-ip>:<port>`, siehe `render_targets.py`.
   - **Kein 8080** auf app-staging und db-prod: cAdvisor läuft nur auf app-prod und ops (`cadvisor` in envs, agents/compose).
   - Sonst exakt wie die Liste: 12345 nur auf app-prod, nicht auf ops/db; ops-Bridge 172.30.84.0/24 → 9100/8080/3100; keine Regel für 172.30.83.0/24.
2. **cloud-init als Modul** (`infra/cloud-init/main.tf`), dazu setup.sh, install-runner.sh und docker-apt-key.asc als zusätzliche Dateien, damit Boot-Tests und Root identisch rendern.
3. **Stage-1-IDs** liegen in `tools/stage1-ids.txt`, nicht in infra/scripts. Das Fixture `plan_touches_stage1_id.json` enthält den Platzhalter `@STAGE1_IP_ID@`, den der Test ersetzt. Grund: Die Global Constraint „keine Datei unter infra/ enthält die IDs“ und der CI-grep `infra deploy`. Ein lokaler stage1-id-check läuft schon jetzt im unit-Level.
4. `plan_guard.sh` behandelt zusätzlich `forget` wie delete und gibt bei unlesbarem JSON exit 2 zurück.
5. `ignore_changes = [user_data]` am Instance-Resource. So kommen Änderungen nur über das Hash-Replace, und es gibt keinen Stop/Start-Update-Drift, falls der Provider die user_data anders zurückliest.
6. F-10 „mit Disk“ = Hot-Plug ins laufende VM, gleiche Lage wie das Attach nach einem Replace. Geprüft wird, dass docker startet; ein Postgres-Container wurde in F-10 nicht gestartet (das deckt B-04 auf dem gleichen Mechanismus ab).
7. Testnetz für ops: 10.98.0.0/24 statt 10.1.2.10, damit der Laptop als VPN-Client erscheint. Die anderen VMs bekommen ihre echte IP, und der Laptop erscheint als 10.1.2.10.
8. QEMU-Image `labyrinth-qemu:10.0.13-1` wird lokal aus Debian 13.8 gebaut (Pakete gepinnt), analog zu age; es gibt kein offizielles Image.

## Bedenken
- **Disk bei VM-Replace:** In Provider 0.7.0 prüft das Update von `cloudstack_disk` `HasChange("virtual_machine")` statt `virtual_machine_id` (Bug im Code). Ob das Re-Attach an die neue VM klappt, hängt davon ab, ob Read nach dem Expunge `attach=false` liefert. Ebenso ungetestet: ob das Expunge der VM das Datenvolume wirklich nur detacht. Muss I-03 (Task 17) auf app-staging zuerst prüfen. Option: `delete_protection = true` auf der Disk, falls die CloudStack-Version das kann (nicht gesetzt, weil die Version unbekannt ist).
- **Lock-Datei** enthält nur `linux_amd64`-Hashes. Teammates auf macOS/Windows brauchen `tofu providers lock -platform=…`.
- **deploy hat kein sudo:** systemd-Units für Backup, Prune und Autoscaler kann der Deploy nicht installieren. Task 13 braucht entweder eine Einbettung in cloud-init (wie beim rootfs-Timer) oder eine enge sudoers-Regel. Außerdem: `/etc/labyrinth` und `/opt/labyrinth/autoscaler` gehören deploy, der Autoscaler läuft aber als root. deploy (Gruppe docker) ist ohnehin root-äquivalent, trotzdem notiert.
- Ein Wechsel der Team-Keys ersetzt **alle** VMs (immutable user data). Gewollt, aber für prod nur im Wartungsfenster.
- unattended-upgrades startet ohne Auto-Reboot; Kernel-Updates brauchen einen manuellen Reboot.
- B-04 lief ohne Autoscaler-Timer und ohne Backup-Job, die es noch nicht gibt; der RAM-Puffer (409 MiB) ist aber groß.
- Evidence enthält die Test-Adressen 10.98.0.x aus dem QEMU-Netz und die CIDR 10.98.0.0/16. Das sind keine echten VPN-Clients.
- `.terraform/providers` zeigt bei Nutzung über den Container auf den Plugin-Cache-Pfad im Container. Wer mit nativem tofu arbeitet, braucht ein frisches `tofu init`.

## Manuelle Schritte offen
- Echte Public Keys nach `infra/team-keys/<user>.pub` und `infra/deploy-keys/{staging,production,ops}.pub` legen; vorher schlägt der Plan fehl, und zwar absichtlich.
- Erster `tofu init` mit dem echten Backend, `stage1_snapshot.sh`, Plan, Guard und Apply: Task 16 ff.; braucht cmk, VPN und Credentials.
- Runner auf ops registrieren (`sudo -u runner /opt/actions-runner/config.sh …`).
- `tofu output public_ip` in `deploy/envs/*.json` eintragen.
- Optional nativ installieren: `sudo pacman -S opentofu qemu-base cloud-image-utils`. Dann nutzen die tools.sh-Funktionen die nativen Binaries; ich habe nichts installiert.

## Werte für Global Constraints
- OpenTofu: Tests mit `ghcr.io/opentofu/opentofu:1.13.10@sha256:f89e7907…ae727`; `required_version >= 1.10.0`.
- Provider `cloudstack/cloudstack` = 0.7.0; Source-NAT über `source_nat_ip = true` → `source_nat_ip_id`/`source_nat_ip_address` (1 öffentliche IP).
- Docker CE Major **29** (apt-Pin `5:29.*`, getestet mit 29.10.1); compose-Plugin aus dem Docker-Repo.
- GitHub Actions Runner **2.338.2**, sha256 `baebf204307bac6193480852732f0aba2ae97b6c5597c244f4d5558390147c40` (gleich dem Asset-Digest).
- Ubuntu-Cloud-Image für die Boot-Tests: noble release-20261017, sha256 `04e8f246…6b94` (gecacht in `~/.cache/labyrinth`).
- Host-ufw (ersetzt den Verweis „DESIGN §5.3“), alle tcp:

  | VM | Regeln |
  |---|---|
  | alle | 22 von 10.1.2.10 |
  | ops | 22 und 3000 von 10.98.0.0/16; 3100 von 10.1.2.0/24; 9100, 8080, 3100 von 172.30.84.0/24 |
  | app-prod | 9082–9091 von 10.98.0.0/16 **und von 10.1.2.10**; 9100, 8080, 8899, 12345 von 10.1.2.10 |
  | app-staging | 9182 von 10.98.0.0/16 **und von 10.1.2.10**; 9100, 8899 von 10.1.2.10 |
  | db-prod | 5432 von 10.1.2.20; 9100, 9187 von 10.1.2.10 |

- B-04: MemAvailable 409 MiB in 1 GB (Offering s2.1c1g für app-staging bestätigt).
- Level `boot`: ca. 9,3 min (Budget 20).
- Stage-1-IDs liegen in `tools/stage1-ids.txt`. Der CI-Check `stage1-id-check` aus Task 13 kann die IDs von dort lesen, wie es `tests/levels/unit.sh` tut.

## Fix round 1 (Basis df86743, Commit d244ff3)

**Ergebnis:**
- `tests/check.sh unit` → ALL PASSED (20261202T103006Z). Neu: `PASS prepare-data`; plan-guard hat jetzt 20 Fälle.
- `tests/check.sh boot` → ALL PASSED (20261202T103114Z):
  - b01 86 s, b02 60 s, b03 66 s;
  - f10 139 s;
  - **f10-foreign-disks 98 s** (neu);
  - b04 175 s, MemAvailable 409 MiB.
- Die neue Evidence ist an die bestehenden Dateien B-01..04 und F-10 angehängt; die alten Läufe bleiben stehen.
- INDEX-Nachträge vor dem Lauf, Ergebnisse danach eingetragen; 5 CHANGELOG-Zeilen.
- gitleaks clean. Keine VMs, Container oder Disks übrig.

**I1, prepare-data.sh:**
- Eine Disk zählt nur als leer, wenn `blkid -p` exakt rc 2 liefert.
- Vor `mkfs` prüft `verify_blank` zusätzlich:
  - nach `udevadm settle` findet `blkid -L team02-data` nichts;
  - `wipefs -n` gibt nichts aus und schlägt nicht fehl;
  - `cmp -s -n 1048576 dev /dev/zero` liefert rc 0. rc 1 (Daten) und rc 2 (Lesefehler) → exit 1.
- `log` geht jetzt nach stderr; vorher wäre die Ausgabe in `$(blank_disk)` gelandet.
- Neu: `infra/cloud-init/test_prepare_data.sh` mit 16 Fällen über gestubbte Tools. Gegen das alte Skript **rot (8 failed)**: blkid 4, 8 und 1, wipefs mit Ausgabe bzw. Fehler, cmp 1 und 2, Label nach settle. Gegen das neue Skript grün. Läuft im unit-Level.
- Boot: neuer Check `boot-f10-foreign-disks`. db läuft ohne Volume, dafür mit einer Swap-Signatur-Disk und einer Disk aus Zufallsbytes ohne Signatur. Ergebnis: Swap übersprungen, Random 4× abgelehnt („first MiB … not zero“), kein mkfs, docker inactive, die ersten 8 MiB beider Disks sha256-gleich, Swap-Signatur intakt → PASS.

**I2, plan_guard.sh:**
- Als Prod-VM gilt `type == cloudstack_instance` mit `index` ∈ {app-prod, db-prod} (auch in Modulen) oder mit before/after-Name `^team02-(app|db)-prod$`.
- update, delete und forget brauchen `ALLOW_PROD_VM`.
- Eine leere Action-Liste oder Actions außerhalb {no-op, read, create, update, delete, forget} sind ein Finding.
- Neue Fixtures:
  - `plan_module_prod_vm` → 1;
  - `plan_renamed_prod_vm` → 1, mit `ALLOW_PROD_VM` für seine Adresse → 0;
  - `plan_empty_actions` → 1;
  - `plan_unknown_action` (`move`) → 1.
- Vor der Implementierung rot (4 failed), danach grün.

**R25, Unit-Installer:**
- `/usr/local/sbin/team02-install-units`: root:root, 0755. Das Skript:
  - nimmt keine Argumente;
  - kopiert `/opt/labyrinth/units/` mit `cp -RP` in ein privates Root-Tempdir (kein Swap während der Prüfung möglich);
  - verweigert den ganzen Lauf bei Symlinks, Nicht-Regulärdateien oder Namen außerhalb `labyrinth-<name>.service|timer`;
  - installiert die Units mit 0644 root nach `/etc/systemd/system`, ruft `daemon-reload` auf und danach `enable --now` für jeden Timer.
- `/etc/sudoers.d/team02-deploy` (0440): `deploy ALL=(root) NOPASSWD: /usr/local/sbin/team02-install-units ""`. `setup.sh` prüft die Datei mit `visudo -cqf`, entfernt sie bei Fehler und bricht ab.
- `/opt/labyrinth/units` (deploy, 0755) gibt es auf allen VMs.
- `assert_host.sh` prüft:
  - `sudo -n -l` listet genau diese eine Zeile;
  - `sudo -n true` und der Aufruf mit Argument werden abgelehnt;
  - Owner und Mode des Skripts;
  - ein gültiger Timer wird installiert und aktiv;
  - ein Symlink auf /etc/shadow und ein fremder Name werden abgelehnt.
- Läuft in B-01..B-04 und F-10 grün. Dokumentiert in `infra/README.md`.

**Minors:**
- **README:**
  - Abschnitt zu den eingebetteten Dateien: cloud-init/*, `rootfs_metrics.sh`, dessen Unit und Timer und `deploy/envs/*.json` lösen das Ersetzen aller einbettenden VMs aus, db-prod und app-prod eingeschlossen. Der Guard stoppt das ohne `ALLOW_PROD_VM`.
  - Lock-Datei-Plattformen korrigiert.
  - Guard-Beschreibung, Blank-Disk-Regeln und Tests aktualisiert.
- **Forwards:** Die Game-Port-Ranges kommen jetzt aus `deploy/envs/{prod,staging}.json`, derselben Quelle wie ufw. Die tftest pinnt das Ergebnis.
- **plan.tftest.hcl:**
  - Stage-1-Assertion: Die Needles kommen aus `../tools/stage1-ids.txt` plus `team02-game-01`. Geprüft werden nur konfigurierte Werte, denn computed-Attribute sind im Plan unknown; mein erster jsonencode-Versuch über ganze Ressourcen lief deshalb vakuös grün und wurde verworfen.
  - Mutationen: Stage-1-Name bzw. -Adresse in `display_text` → rot.
  - Eine Zusatz-Assertion verhindert, dass die ID-Liste leer ist.
  - Kommentar: der Regex ist absichtlich case-sensitive.
- **F-10:** Der INDEX zitiert B-04 als Beleg, dass Postgres mit Volume läuft. F-10 prüft schon „kein Postgres-Prozess, kein Verzeichnis“.
- **Lock-Datei:** Aussage im Bericht korrigiert (siehe oben).

**Zusätzlich gefunden und behoben:**
- Durch install-units wuchs die ops-user_data auf 32 820 Zeichen base64 und lag damit über dem CloudStack-Limit von 32 768.
- Fix: Die Instances bekommen jetzt `base64gzip(cloud-config)`, für ops etwa 14,3 KB. Der Provider reicht base64 unverändert durch (`getUserData`), cloud-init entpackt gzip.
- Die Boot-Tests booten genau diese gzip-Form; im VM beginnt `user-data.txt` mit 1f 8b.
- tftest: Inhaltsprüfungen laufen auf `module.cloud_init[*].user_data`; Größe und Gleichheit (`== base64gzip(...)`) werden an der Instance geprüft.

**Abweichungen und Bedenken:**
- deploy kann über den Installer beliebige `labyrinth-*.service` als root ausführen lassen, ist damit also faktisch root. deploy ist aber ohnehin in der Gruppe docker (root-äquivalent); die Regel begrenzt nur die sudo-Fläche. So im README festgehalten.
- Wechsel von Plain- zu gzip-user_data: Beim ersten echten Apply ist das ohnehin create. Gilt aber für jede künftige Änderung (Hash über den Klartext).
- Der foreign-disk-Test braucht `mkswap` auf dem Host (util-linux).
