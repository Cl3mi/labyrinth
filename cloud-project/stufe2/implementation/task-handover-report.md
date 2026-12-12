# Bericht Task "handover" (R37–R39)

Status: DONE_WITH_CONCERNS (siehe Bedenken). Commit `b1863dd` auf `stufe2`, nicht gepusht.

## Umgesetzt

### R37 – Team-Keys ohne VM-Ersatz
- `infra/vms.tf`: zweite Modulinstanz `module.cloud_init_hash` mit `team_keys = {}`;
  `terraform_data.user_data` hasht deren Ausgabe. Instanz-`user_data` enthält weiter
  alle aktuellen Keys. Neuer Output `user_data_hash`.
- `infra/tests/plan.tftest.hcl`: Hash-Assertions angepasst; neue Runs
  `hash_baseline` (apply gegen Mock, nur `terraform_data` per `plan_options.target`,
  weil Plan-Runs Outputs als unknown weitergeben und `prevent_destroy` sonst den
  Cleanup blockiert), `team_keys_change_keeps_hash` (Fixture `team-keys-one`),
  `other_change_changes_hash` (Fixture `deploy-keys-alt`). Negativkontrolle
  manuell: Hash wieder über `module.cloud_init` → 2 Runs rot.
- `infra/scripts/vm_ssh_lib.sh` (neu, geteilt): Laptop → ops (Public-IP:22) → VM
  per `ProxyCommand ssh -W` (ProxyJump würde die -o Optionen nicht weitergeben);
  IPs aus `infra/locals.tf`, Public-IP aus `deploy/envs/staging.json`; Host-Keys
  aus `infra/known_hosts` strikt mit `HostKeyAlias=<vm>`, sonst eigenes
  `~/.ssh/known_hosts`. Test-Hooks `VM_SSH_HOST/PORT/JUMP/OPTS`, `DEPLOY_ENVS_DIR`.
- `infra/scripts/team_users.sh [--dry-run] <vm>...`: lokale Prüfungen (Name,
  reserviert, genau eine Key-Zeile ohne Optionen, `ssh-keygen -l`, mindestens ein
  Key, Key des Aufrufers vorhanden), dann pro VM eine Verbindung mit
  `sudo -n bash -s`. Remote: Prüft `/etc/team02/name`; legt User an wie cloud-init
  (`useradd -m -s /bin/bash -G sudo`, `passwd -l`, `~/.ssh` 0700,
  `authorized_keys` 0600), Sudo-Regel in `/etc/sudoers.d/91-team02-users` nur für
  User ohne Regel in `90-cloud-init-users` (visudo-geprüft); AllowUsers-Zeile in
  `10-team02.conf` neu, `sshd -t` (Rollback bei Fehler), `systemctl reload ssh`;
  Entfernte: aus AllowUsers und Gruppe sudo, `authorized_keys` geleert,
  `usermod -L -e 1` (Expiry, weil `passwd -l` bei UsePAM Key-Login nicht sperrt),
  Regel aus `90-cloud-init-users` entfernt, Home bleibt. Wieder hinzugefügt:
  Expiry gelöscht.
- Tests: `infra/scripts/test_team_users.sh` (Unit, Stubs für ssh/ssh-keyscan),
  Shellcheck des Remote-Heredocs in `unit_shellcheck`, Boot-Check B-05
  (`tests/boot/team_users_local.sh`).

### R38 – Host-Keys im Repo
- `infra/known_hosts` (nur Header-Kommentar).
- `deploy/scripts/with_deploy_key.sh`: `SSH_KNOWN_HOSTS` wenn gesetzt und nicht
  leer, sonst `infra/known_hosts` (Hook `DEPLOY_KNOWN_HOSTS_FILE`), Abbruch wenn
  beide ohne Eintrag. `ssh_lib.sh`: ohne `DEPLOY_KNOWN_HOSTS` → `infra/known_hosts`.
- `infra/scripts/collect_host_keys.sh [--ops-fingerprint SHA256:..] [<vm>...]`:
  ops-Key aus Datei oder per ssh-keyscan + Fingerprint-Vergleich (Konsole, Option
  oder interaktive Bestätigung); eine Verbindung zu ops: eigener Key aus
  `/etc/ssh/ssh_host_ed25519_key.pub` (muss dem geprüften entsprechen) + keyscan
  der anderen VMs; nicht antwortende VMs behalten alte Zeile.
- Tests: Auswahl in `test_deploy.sh` (6 Fälle + Dateimodi), Skript in
  `test_team_users.sh` und B-05.
- Workflows: Variable bleibt (kommentiert als optionaler Override).

### R39 – Authentifizierter Pull
- `delivery.yml`: beide Deploy-Jobs `permissions: contents: read, packages: read`,
  `GHCR_USER: github.actor`, `GHCR_TOKEN: secrets.GITHUB_TOKEN`.
- `deploy.sh`: Token nur in Shell-Variable (unset/nicht exportiert), `GHCR_USER`
  validiert; `activate` schickt den Token per `printf | on_vm` auf stdin an
  `host_steps.sh activate --ghcr-login '<user>' ...`; Dry-Run zeigt
  "(token on stdin)".
- `host_steps.sh`: `docker login ghcr.io -u <user> --password-stdin`, Pulls,
  `docker logout ghcr.io`; Trap EXIT/HUP/INT/TERM loggt auch bei Fehlern aus;
  fehlgeschlagener Login verwirft `.env.new`.
- Tests: `test_host_steps.sh` (Reihenfolge, Logout bei Erfolg/Pull-Fehler/
  Login-Fehler, Token nur auf stdin), `test_deploy.sh` (Dry-Run, echter Lauf mit
  ssh-Stub: Token auf stdin, nie in argv/Ausgabe; ohne Token wie bisher).

### Doku
- `infra/team-keys/README.md`, `infra/README.md`, `deploy/README.md`,
  `cloud-project/stufe2/CHANGELOG.md` (3 Zeilen), `evidence/INDEX.md` (B-05),
  `DESIGN.md` (D4, D8, M4 Punkt 8, M7, Phase 2), `PLAN.md` (Task 12 vms.tf,
  Global Constraints Hosts, Task 16 Step 2 + Step 4). DELIVERY_ENABLED = true und
  der fine-grained Token vom Shared Drive sind so beschrieben.
- Controller-Zeile in PLAN.md (Step 4b) erhalten.

## Tests
- `tests/check.sh unit` → ALL PASSED (RUN_ID 20261208T175138Z), inkl. neuem Check
  `team-users`, `tofu` mit 6/6 Runs.
- `tests/check.sh boot` → ALL PASSED (RUN_ID 20261208T175327Z): B-01, B-02, B-03,
  **B-05 (neu, 62 s)**, F-10 (beide), B-04, D-03. Evidence `evidence/2026-12-08_*.txt`
  committed (kein 10.98.x.x darin).
- gitleaks auf den gestagten Änderungen: no leaks found.
- Aufgeräumt: keine VMs/`s2t-`-Container, `tests/out/boot*` gelöscht.
- `infra/.terraform`: nur `tofu init -backend=false` (wie die Unit-Stufe);
  `.terraform/terraform.tfstate` (Backend-Config) vorher/nachher gleicher Hash;
  `modules.json` kennt jetzt `cloud_init_hash` (braucht der echte Plan ohnehin).

## Bedenken / offen
- **Das vorher geprüfte Plan p1 ist veraltet** (neues Modul, neuer Output): vor dem
  Apply neu planen; der Hash ändert sich gegenüber p1 (anderer Input), da noch
  nichts angewendet ist, ohne Folgen.
- `team_users.sh` und `collect_host_keys.sh` sind nur lokal getestet (QEMU, ohne
  echten Bastion-Hop; der ProxyCommand-Pfad ist nur im Unit-Test mit Stub geprüft).
  Erster echter Lauf nach Apply #1.
- Laufende Sessions entfernter User werden nicht beendet (dokumentiert:
  `sudo pkill -u <user>`).
- Der GITHUB_TOKEN-Pull braucht, dass das Package dem Repo Lesezugriff gibt (gilt,
  wenn der Workflow dieses Repos es gepusht hat); in deploy/README dokumentiert.
- Erster ops-Host-Key: Fingerprint muss aus der CloudStack-Konsole/-Konsolenlog
  kommen; ob das Konsolenlog in der UI erreichbar ist, ist ungeprüft.
- Team-Doc (Artifact „implementation notes“) nicht aktualisiert: Controller.
- Nicht gestaged (Controller): HANDOVER.md, backup.yml, backup_test.yml,
  R-02-local evidence. PLAN.md als Ganzes gestaged, inkl. Controller-Zeile Step 4b.

## Manuelle Schritte
- Keine neuen. Nach Apply #1: `collect_host_keys.sh --ops-fingerprint …` und
  `infra/known_hosts` committen (in PLAN Task 16 Step 2 eingetragen).

## Fix round 1

Commit `789851b` (auf 406f3d5), nicht gepusht. Status: DONE.

- **I1:** `setup.sh` schreibt `ssh-keygen -l` aller Host-Keys nach
  `/etc/issue.d/team02-hostkey.issue` (+ `agetty --reload`); Header von
  `collect_host_keys.sh`, infra/README, PLAN Task 16, HANDOVER: "VM-Konsole in der
  CloudStack-UI öffnen, ED25519-Zeile lesen". Boot-Check in `assert_host.sh` (alle
  Profile): ED25519-Fingerprint der Datei = per `ssh-keyscan` vom Host gelesener Key.
- **I2:** Runner-Registrierung gegen den echten Stand geprüft (ops-Boot-VM):
  `/opt/actions-runner` gehört `runner`, Modus 0755. `svc.sh` gibt es erst nach der
  Registrierung (config.sh erzeugt es aus `bin/systemd.svc.sh.template`). Doku:
  `read -rs RUNNER_TOKEN`; `sudo -u runner bash -c 'cd /opt/actions-runner &&
  ./config.sh --unattended … --token "$0" …' "$RUNNER_TOKEN"`; `sudo bash -c 'cd
  /opt/actions-runner && ./svc.sh install runner && ./svc.sh start'`. Abweichung
  vom vorgegebenen `cd` + `sudo -u runner ./config.sh`: funktioniert auch (Verz.
  0755), die gewählte Form hält den Token aus der History und braucht kein
  Verzeichnisrecht. Boot-Check: `config.sh --version` als runner → 2.338.2,
  Template vorhanden.
- **I3:** DESIGN D8 und §7-Layout: Planungsdokumente seit 03.12. committed.
- **I4 (R40):** Job `prod-gate` (ubuntu-latest, sparse checkout von
  `deploy/envs/prod.json`) → Output `live`; deploy-prod und verify-prod `needs`
  prod-gate und `&& needs.prod-gate.outputs.live == 'true'` (alte Guards
  unverändert). `test_workflows.py`: Prüfung + 6 Negativ-Fixtures. PLAN Task 18:
  ein Commit mit `live: true`, public_ip, age.pub, Prod-known_hosts; da `live`
  jetzt auch Monitoring einschaltet, steht im PLAN/deploy-README, dass
  Probe-Alerts für ein paar Minuten feuern können und `live: false` beides stoppt
  (`render_targets.py`-Docstring angepasst). HANDOVER + deploy/README: Jobs warten
  auf den Runner, Abbruch nach 24 h, Lauf nach dem known_hosts-Commit nötig.
- **I5:** HANDOVER: `read -rs GH_TOKEN && export GH_TOKEN && gh …; unset GH_TOKEN`
  mit Begründung (History-Datei, Prozessliste).
- **M1:** Reihenfolge in team-keys/README und HANDOVER (Hinzufügen: vom PR-Branch
  syncen, dann mergen; Entfernen: mergen, syncen, Delivery erneut).
- **M2:** Warnung bei HEAD hinter `origin/cloud-project`; auf der VM Abbruch, wenn
  der eigene Key ≠ aktuelle authorized_keys, außer `--force` (Unit: Argument; Boot:
  Abbruch + authorized_keys unverändert). Die Warnung selbst ist nicht automatisch
  getestet.
- **M3:** Abbruch ohne AllowUsers-Zeile (Boot-Check, Zeile wird zurückgelegt).
- **M4:** `act_quiet` für `passwd -l`; Boot prüft die "would: passwd -l"-Zeile.
- **M5:** `~/.ssh/config`-Snippet in infra/README ("SSH from your laptop"), aus
  HANDOVER verlinkt.
- **M6:** delivery.yml-Kommentare und deploy/README ohne Required Reviewers;
  zusätzlich Revisionsnotizen in DESIGN (Delivery-Entscheidung, M4 Schritt 2).

Tests: unit ALL PASSED (20261208T220610Z, nach letzter Änderung erneut
20261208T224138Z). Boot: Lauf 20261208T220730Z FAIL nur in B-01 an der
`svc.sh`-Prüfung (Annahme falsch, s. I2; im Evidence und INDEX belassen),
korrigiert; Lauf 20261208T222606Z ALL PASSED (8/8). gitleaks gestaged: no leaks.
Keine VMs/Container übrig, `tests/out/boot*` gelöscht. Controller-Dateien
(PLAN.state.md, implementation/progress.md) nicht angefasst.

Offen: setup.sh ändert die User Data → Plan p1 ist ohnehin neu zu erstellen.
Ob agetty auf der echten CloudStack-VM `/etc/issue.d` zeigt, ist nur in QEMU
belegt (Datei-Inhalt geprüft, nicht der Bildschirm).
