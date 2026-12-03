# Task 13 – Bericht: Pipelines und Supply Chain

**Status:** DONE_WITH_CONCERNS (alles lokal Mögliche erledigt und grün; Push/PR, C-01 und alles Cloud-seitige bewusst offen)
**Commit:** `66c0c3a` „Delivery pipeline: deploy by digest, migration job, drain rollout, host audit“ auf `stufe2` (Basis `d244ff3`), nicht gepusht.

## 1. Was gebaut wurde und wo

| Datei | Inhalt |
|---|---|
| `.github/workflows/ci.yml` | push + PR auf `main` und `cloud-project`. Jobs: `build-and-test` (`tests/check.sh unit`, danach Client-Tests, Coverage-Summary, LOC unverändert), `lint` (hadolint, shellcheck/actionlint/yamllint/stage1-id-check über `CHECK_FILTER`, gitleaks über die ganze History), `python-tests`, `tofu`, `promtool`, `compose`, `image` (`tests/check.sh image --only` inkl. Trivy-CRITICAL-Gate, danach `tests/db/test_roles.sh`). `permissions: contents: read`, alle Actions per Commit-SHA mit Versionskommentar. |
| `.github/workflows/delivery.yml` | build (Image-Level einmal, dann `docker push ghcr.io/cl3mi/labyrinth-server:<sha>`, Digest als Output; `workflow_dispatch(digest, no_drain)` für Rollback ohne Build) → deploy-staging (`[self-hosted, team02, ops]`, `environment: staging`) → verify-staging (`tests/check.sh remote staging`) → deploy-prod (`environment: production`) → verify-prod. Concurrency-Gruppe pro Environment, `cancel-in-progress: false`. |
| `.github/workflows/ops.yml` | Änderungen in `deploy/ops/**`, `deploy/agents/**` (u. a.) → `environment: ops` → `deploy.sh ops`. |
| `.github/workflows/codeql.yml` | java-kotlin, python, actions (build-mode none), auf `cloud-project` + wöchentlich. |
| `.github/dependabot.yml` | maven (Contracts, ManagementClient, Server), docker (`/Labyrinth.Server`), docker-compose (4 Stacks), github-actions; wöchentlich, `target-branch: cloud-project`. |
| `.github/actionlint.yaml`, `.github/yamllint.yml`, `.gitleaksignore` | Runner-Labels, SC2129 nur für den unveränderten Coverage-Step ignoriert; yamllint-Regeln; 3 Fehlalarme der History (RFC-6455-Beispiel-Nonce ×2, erfundenes Token im Redaction-Test). |
| `deploy/scripts/deploy.sh` | `deploy.sh staging|prod <digest> [--no-drain] [--dry-run]`, `deploy.sh ops`. Ablauf gemäß Brief (siehe deploy/README.md), Trap entfernt Pause-Datei, gerenderte Dateien, SSH-Master. |
| `deploy/scripts/host_steps.sh` | Schritte auf der VM: pull, agents, db (up → migrate → set_monitor_password [→ exporter]), pause, app (Traefik, Autoscaler-Dateien, gestoppte Games `up -d --no-start --no-deps`, Minimum starten, `rollout.py`), ops (render_targets, render_webhook_url, Stack), units (`sudo team02-install-units`). |
| `deploy/scripts/rollout.py` + `test_rollout.py` | `decide_next(...)` exakt nach Interface; `main()` mit `--dry-run`, `--no-drain`, `--max-wait 600`, `--batch` (1 / 2 bei no-drain). |
| `deploy/scripts/ssh_lib.sh`, `with_deploy_key.sh` | SSH als deploy, `StrictHostKeyChecking=yes` + `HostKeyAlias=<vm>`, ControlMaster pro VM; Key/known_hosts aus Env in 0600-Tempdateien. |
| `deploy/scripts/render_env.py` (+Tests) | mehrere Rollen pro Datei (gemeinsame Keys müssen übereinstimmen), Rolle `agents` (VM_IP/ALLOY_ENV/ALLOY_VM), Env `ops`, Nicht-IP-`public_ip` für staging/prod abgelehnt, `DEPLOY_ENVS_DIR` und optional `image_repo` nur für lokale Testkopien. |
| `deploy/scripts/test_deploy.sh` | Dry-Run: Schrittreihenfolge prod/staging/ops, Pause-Datei zuletzt entfernt, kein Secret im Output, keine Datei übrig, Ablehnungen (Tag statt Digest, Platzhalter-IP, fehlendes Secret). |
| `tests/security/host_audit.sh` | Listener (exakt außerhalb Loopback, Loopback nur aus Liste), `.env` 600/deploy, `sshd -T`, ufw exakt, Container non-root (Alloy/cAdvisor: root ohne Caps), cap_drop ALL, nicht privileged, keine Ports außer 127.0.0.1, **D-03** (alle Game-Container inkl. gestoppter auf dem Digest), `/srv/data` + Marker. |
| `tests/levels/remote.sh` | `tests/check.sh remote <env> [--public]`: probe 101, smoke, game (nur staging), Lobby-Eintrag `<prefix> #1` mit `ws://<public_ip>:<port>`. |
| `tests/boot/deploy_local.sh` + Boot-Check `boot-d03-deploy-staging` | echter Deploy auf die QEMU-Boot-VM (siehe 4). |
| `infra/cloud-init/host-facts.sh` + `main.tf` | `team02-host-facts` (root, read-only, ohne Argumente: `sshd -T`, ufw); sudoers erlaubt deploy dies zusätzlich zu `team02-install-units`. |
| `infra/cloud-init/install-units.sh`, `setup.sh`, `infra/README.md` | Task-12-Minors: PATH/umask 022, Kopie via `runuser -u deploy -- tar … | tar --no-same-owner`; „# 2.“-Duplikat umnummeriert; README: zh:-Hashes aller Plattformen. |
| `tests/lib/tools.sh` | `actionlint` 1.7.7, `yamllint` 1.37.1 (pipelinecomponents/yamllint 0.35.1), `gitleaks` 8.28.0 – native zuerst, sonst Image per Tag+Digest. |
| `tests/check.sh`, `tests/lib/common.sh`, `test_check.py` | `CHECK_FILTER`, `remote <env> --public`; Selbsttest für den Filter. |
| `tests/levels/unit.sh` | neue Checks `compose` (config + compose_audit je VM mit genau den Env-Dateien von deploy.sh), `deploy-dry-run`, `workflows`. |
| `tests/lib/test_envs.sh` | Testkopie von deploy/envs (public_ip 192.0.2.7), genutzt von stack.sh, staging_game.sh, unit, deploy-Tests. |
| `deploy/README.md` | Pipelines, Deploy-Ablauf, **Liste aller Secrets/Variablen**, lokale Tests. |
| CHANGELOG, evidence/INDEX.md | 9 CHANGELOG-Zeilen; INDEX: F-07 Rollout-Teil, Task-13-Abschnitt, D-03 (Kriterium vor dem Lauf, Ergebnis), C-01 (offen). |

Lücken aus früheren Tasks (Controller-Notes), wie geschlossen:
- **Autoscaler:** `autoscaler.py` + `lobby.py` nach `/opt/labyrinth/autoscaler/` (deploy-owned laut cloud-init; Python findet lobby.py im Skriptverzeichnis), `/etc/labyrinth/autoscaler.env` mit `COMPOSE_DIR=/home/deploy/labyrinth`, dessen `.env` `COMPOSE_PROJECT_NAME`/`COMPOSE_FILE` (absolut) trägt – lokal verifiziert, dass Compose das mit `--project-directory` liest; auf der VM schrieb der Autoscaler-Lauf seine Metriken. Pause-Datei während des App-Schritts, Entfernen im Trap. Units über `team02-install-units`.
- **Agents:** `render_env … ,agents --vm …` liefert VM_IP/ALLOY_ENV/ALLOY_VM pro Host (Namen wie render_targets.py).
- **Ops:** render_webhook_url.sh vor `compose up`; `/srv/data/alertmanager-secret` legt cloud-init an; render_targets.py-Ausgabe nach `/srv/data/prometheus-targets`.
- **DB:** set_monitor_password.sh bei jedem Deploy nach migrate.sh.
- **Staging:** Services immer namentlich; kein plain `up -d` auf App-VMs.
- **render_env:** Nicht-IP-public_ip abgelehnt.
- **F-07:** Test `test_dry_run_ignores_spoofed_idle_duplicate`; INDEX F-07 ergänzt.

## 2. TDD rot/grün (rollout.py)

Rot (Stub, `decide_next`/`main` werfen NotImplementedError):
```
ERROR: test_batch_limits_selection … test_empty_when_nothing_eligible … test_idle_without_connections_first …
test_lobby_idle_but_connected_not_drained … test_no_drain_returns_batch_ascending … test_occupied_chosen_after_600s …
test_dry_run_ignores_spoofed_idle_duplicate … test_dry_run_picks_idle_instance … test_refuses_image_without_digest …
test_rolls_until_nothing_pending
Ran 10 tests in 0.003s
FAILED (errors=10)
```
(Davor ohne Modul: `ModuleNotFoundError: No module named 'rollout'`.)
Grün nach Implementierung: `Ran 10 tests in 0.002s  OK` (6 Plan-Tests + F-07-Dry-Run + 3 weitere main-Tests).

## 3. Ausgeführte Befehle und PASS-Zeilen

- `tests/check.sh unit` (final, nach dem letzten Code-Change) → `ALL PASSED (20261202T151026Z)`, u. a. `PASS python-deploy/scripts`, `PASS shellcheck 24s`, `PASS tofu 1s`, `PASS compose 1s`, `PASS deploy-dry-run 0s`, `PASS workflows 2s`, `PASS stage1-id-check 1s`.
- `tests/check.sh image` (unit + image, RUN 20261202T14…): alle Image-Checks PASS (`image-build`, `image-hadolint`, `image-start-healthy 15s`, `image-hardening`, `image-smoke-lobby`, `image-smoke-game-db 10s`, `image-trivy-critical 5s`); in diesem Lauf **FAIL tofu**: der `tofu test` „keine secret-artigen Wörter in user_data“ schlug auf meine Kommentare/grep-Liste in `host-facts.sh` an („secret“, „password…“). Behoben (Kommentar umformuliert, volles `sshd -T`), danach `CHECK_FILTER='^tofu$' … → PASS tofu`, finaler Unit-Lauf grün. Image-Level wurde danach nicht wiederholt (die Änderung betrifft nur cloud-init).
- `tests/check.sh boot` (nach der letzten cloud-init-Änderung) → `ALL PASSED (20261202T145519Z)`: `PASS boot-b01-ops 91s`, `PASS boot-b02-app 61s`, `PASS boot-b03-db 61s`, `PASS boot-f10-no-data-disk 138s`, `PASS boot-f10-foreign-disks 98s`, `PASS boot-b04-staging-1g 174s`, `PASS boot-d03-deploy-staging 251s`. Gesamt ≈ 14 min.
- `actionlint` (über tools.sh, inkl. shellcheck der run-Skripte) → sauber; `yamllint -c .github/yamllint.yml .github` → sauber.
- `gitleaks git` über die History → nach `.gitleaksignore` „no leaks found“ (auch nach dem Commit); `gitleaks dir cloud-project/stufe2/evidence` → no leaks; Evidence ohne `10.98.x.x`.
- `deploy/scripts/test_deploy.sh` → `test_deploy: all checks passed`.

## 4. Lokal bewiesen vs. nur auf Staging beweisbar

**Lokal bewiesen** (D-03-Lauf auf frischer `boot_local.sh app-staging`-VM, echtes cloud-init, echter deploy-User/-Key aus der „ops“-Adresse, Host-Key-Prüfung; Registry lokal per Reverse-SSH-Forward, Fake-Lobby, Wegwerf-Secrets):
- deploy.sh staging Digest A in 93 s inkl. Audit; Lobby-Eintrag `Team02 Staging #1|ws://127.0.0.1:9182`; `tests/check.sh remote staging` (probe, smoke, game, lobby) grün gegen den weitergeleiteten Port;
- Autoscaler-Timer aktiv, Lauf mit deployter Konfiguration schreibt `labyrinth_instance_running{env="staging",instance="1"} 1`;
- `rollout.py --dry-run` mit echtem Traefik: mit verbundenem Client (2 Verbindungen) nicht gewählt, ohne gewählt;
- deploy.sh Digest B: game-1 neu erstellt auf B (Drain);
- Audit-Negativkontrollen: Listener 0.0.0.0:9999, `.env` 0644, gestopptes game-1 auf anderem Digest (D-03) – alle gefunden;
- SIGTERM während Deploy: Exit 143, keine Pause-Datei, keine gerenderte Datei;
- Dry-Run-Reihenfolge prod/ops, Ablehnungen; Workflows actionlint-/yamllint-sauber; Compose-Config je VM.

**Nur auf Staging/GitHub beweisbar:**
- dass die Workflows auf GitHub laufen (C-01), Self-hosted-Runner-Labels, Environment-Secrets, required reviewers, Fork-PR-Policy;
- echter GHCR-Push/-Pull per Digest (lokal: Registry auf dem Laptop);
- Deploy über das Netz 10.1.2.0/24 vom Runner, prod-Pfad (db-prod + app-prod getrennt, postgres-exporter, alloy/cadvisor) und **ops-Pfad komplett** (ops-Stack nie lokal per deploy.sh deployt; Listener-Erwartungen für ops/db-prod/app-prod in host_audit.sh sind aus der Konfiguration abgeleitet, nicht gemessen);
- Backup-Units (age.pub fehlt noch → Warnung, keine Units);
- echter Lobby-Eintrag mit `ws://<s2-ip>:9182`, Rollout unter echten Spielern, D-03 auf Staging (Task 17).

## 5. GitHub-Secrets und -Variablen (auch in deploy/README.md)

| Environment | Secrets | Variablen |
|---|---|---|
| `staging` | `DEPLOY_SSH_KEY`, `DB_OWNER_PASSWORD`, `DB_APP_PASSWORD`, `DB_MONITOR_PASSWORD`, `S3_ACCESS_KEY`, `S3_SECRET_KEY` | `SSH_KNOWN_HOSTS` |
| `production` (required reviewers) | dieselben sechs | `SSH_KNOWN_HOSTS` |
| `ops` | `DEPLOY_SSH_KEY`, `NTFY_TOPIC`, `GRAFANA_ADMIN_USER`, `GRAFANA_ADMIN_PASSWORD` | `SSH_KNOWN_HOSTS` |
| Repository | keine (Build nutzt `GITHUB_TOKEN`, `packages: write`) | `DELIVERY_ENABLED` (`true` erst nach Runner-Registrierung/RC-01) |

`SSH_KNOWN_HOSTS`: Zeilen `<vm-name> <typ> <key>` (HostKeyAlias = VM-Name).

## 6. Abweichungen vom Brief

1. **`DELIVERY_ENABLED`-Gate** zusätzlich zur `if:`-Bedingung auf allen Self-hosted-Jobs: verhindert, dass nach dem Merge ein Deploy (und damit eine Registrierung in der echten Lobby vor RC-01) startet, sobald ein Runner existiert. Ohne Variable werden die Jobs übersprungen statt gequeued – „cancel them then“ entfällt.
2. **verify-Jobs ohne `environment`** und ohne erneuten `host_audit.sh`: `deploy.sh` führt den Audit (inkl. D-03) bereits am Ende pro VM aus; ein zweites `environment: production` würde eine zweite Reviewer-Freigabe erzwingen. verify = `tests/check.sh remote <env>` (Lobby-Check enthalten).
3. **build-Job baut nicht mit build-push-action**, sondern führt `tests/check.sh image --only` aus und pusht genau dieses geprüfte Image (Smoke, Spiel, Trivy vor dem Push).
4. **stage1-id-check** läuft über den bestehenden Unit-Check (`tools/stage1-ids.txt`, Obermenge der grep-Liste im Brief) statt als zusätzlicher fester grep.
5. **Neues Root-Helferskript `team02-host-facts`** in cloud-init (+ sudoers-Zeile): `sshd -T` und `ufw status` brauchen root, deploy hat kein sudo. Read-only, ohne Argumente; assert_host prüft es.
6. **`host_steps.sh`** als VM-seitiges Skript statt vieler SSH-Einzeiler (Quoting, Testbarkeit).
7. **`CHECK_FILTER`** in check.sh, damit die CI-Teiljobs dieselben Checks wie lokal fahren; dadurch neue Unit-Checks `compose`, `deploy-dry-run`, `workflows`.
8. **Erwartete Listener auf App-VMs: alle 10 Traefik-Entrypoints** (staging 9182–9191), siehe Bedenken.
9. `UNHEALTHY_BEFORE_RESTART=30` (aktueller Code-Default seit Task 10) statt 60 aus den Global Constraints.
10. Dependabot zusätzlich mit `docker-compose`-Ökosystem für die Stack-Images.
11. Boot-Level enthält jetzt D-03 (+≈4 min).

## 7. Bedenken

1. **Traefik lauscht auf allen 10 Game-Entrypoints** auch auf staging (9183–9191 ohne Router, von ufw geblockt). Der Audit akzeptiert das und prüft ufw exakt. Sauberer wäre eine pro-Env-Entrypoint-Konfiguration (Compose/Traefik-Änderung + stack-Level) – Folgeaufgabe.
2. **ops-, db-prod-, app-prod-Pfade von deploy.sh und deren Audit-Erwartungen sind nicht auf einer VM gelaufen** (nur Dry-Run/Compose-Config). Erster echter ops-/prod-Deploy kann an Listener-Details scheitern (z. B. Grafana/Loki `*:3000/*:3100` vs. `[::]`), dann Audit-Liste anpassen.
3. **Config-Reload:** Dateien werden in place überschrieben (Inode bleibt, Traefik-File-Provider lädt neu); Prometheus/Alertmanager/Loki/Postgres-Configs werden bei einer Änderung **nicht** neu geladen, solange Compose den Container nicht neu erstellt. Folgeaufgabe: Reload/HUP in host_steps.
4. **DB-Passwort-Rotation** für owner/app ist nicht automatisiert (init läuft nur einmal; nur monitor wird gesetzt) – lokal gesehen, als ein Testlauf neue Zufallspasswörter nutzte. Gehört ins RUNBOOK (D-02, Task 20).
5. **age.pub nicht committed** → keine Backup-Units (deploy warnt). Vor dem ersten Prod-Deploy nötig.
6. **GHCR-Pull:** VMs brauchen ein öffentliches Package (oder Pull-Token).
7. **Delivery parallel zu CI:** Delivery wartet nicht auf ci.yml; der Build-Job prüft das Image selbst, Unit-Tests aber nicht. Optional: Branch-Ruleset „CI grün vor Merge“ (Task 15).
8. `docker-compose`-Dependabot-Ökosystem und CodeQL-`actions`-Sprache sind lokal nicht validierbar.
9. Die gesetzten Action-Versionen (z. B. checkout v6.0.3) sind per `git ls-remote` aufgelöst; ihr Alter ≥ 2 Wochen konnte ich nicht prüfen.

## 8. Offene manuelle Schritte

- **Push von `stufe2` und PR nach `cloud-project`** – nur nach Zustimmung des Users; dann C-01 (CI-Run-URL) eintragen.
- GitHub: Environments `staging`, `production` (required reviewers), `ops` mit den Secrets/Variablen aus Abschnitt 5; Fork-PR-Approval; GHCR-Package public; Branch-Ruleset (Task 15).
- Runner auf ops registrieren mit Labels `team02`, `ops` (Task 16); `SSH_KNOWN_HOSTS` nach dem ersten Boot erfassen; `public_ip` in `deploy/envs/{staging,prod}.json` committen; `deploy/db/backup/age.pub` committen; `DELIVERY_ENABLED=true` erst nach RC-01.
- Team-Doku-Artifact „implementation notes“ aktualisieren (Controller).

## 9. Werte für die Global Constraints

- Rollout: drain `max_wait=600` s, 1 pro Durchgang; `--no-drain` Batches à 2 (umgesetzt).
- Autoscaler-Env (vom Deploy geschrieben): prod `MIN_FREE=2 MIN_RUNNING=2 MAX_INSTANCES=10`, staging `1/1/1`, `IDLE_BEFORE_STOP=300`, `UNHEALTHY_BEFORE_RESTART=30` (GC sagt noch 60 → bitte angleichen).
- Remote-Verzeichnis `/home/deploy/labyrinth`, Compose-Projekte `app` (staging inkl. DB), `db`, `ops`, `agents`.
- deploy sudo: `team02-install-units ""`, `team02-host-facts ""`.
- Tool-Pins: actionlint 1.7.7 (`sha256:887a259a…`), pipelinecomponents/yamllint 0.35.1 (`sha256:9715bee9…`), gitleaks 8.28.0 (`sha256:cdbb7c95…`), registry 2.8.3 (lokaler Test).
- Actions: checkout v6.0.3 `df4cb1c0…`, setup-java v6.2.0 `77dd5b2c…`, cache v6.0.0 `2c8a9bd7…`, upload-artifact v7.0.1 `043fb46d…`, login-action v4.7.0 `81c6f93d…`, codeql-action v4.39.4 `1bd86f2f…`.
- Boot-Level-Budget: jetzt ≈ 14–15 min inkl. D-03 (innerhalb 20 min).
- Gates in der Pipeline: `DELIVERY_ENABLED` (Repo-Variable).

## Fix round 1

**Commit:** `11c5e46` „Delivery fix round 1: activate env only after pull, Traefik guard, reloads“ (FIX_BASE `66c0c3a`), nicht gepusht.

| # | Befund | Umsetzung | Nachweis |
|---|---|---|---|
| I1 | Job-level-Concurrency | `delivery.yml`: eine Workflow-Gruppe `delivery`, `cancel-in-progress: false`, alle 4 Job-Gruppen entfernt; `ops.yml` ebenso (Gruppe `ops`). | actionlint/yamllint sauber |
| I2 | leeres Secret = gesetzt | `render_env.py`: `not secrets.get(k)` → fehlt; CLI übernimmt nur nicht-leere Env-Werte. | Tests `test_empty_secret_counts_as_missing`, `test_cli_empty_secret_fails`; `test_deploy.sh` „empty secret (undefined GitHub secret)“ |
| I3 | `.env` vor dem Pull überschrieben | deploy.sh lädt `.env.new` hoch; neuer Schritt `host_steps.sh activate <agents>`: `docker compose --env-file .env.new pull` (Stack) + Agents-Pull, erst dann `mv`; bei Fehler `.env.new` gelöscht, `.env` unverändert. Der alte `pull game-1`-Schritt entfällt. | `test_host_steps.sh`; Boot D-03 Fall 3b: unbekannter Digest → Deploy scheitert beim Pull, `.env` sha256-identisch, `.env.new` weg, keine Pause-Datei, Autoscaler startet gestopptes game-1 wieder (alte `.env`, Image B) |
| 4 | Zählung laufender Games | `running_count` mit `grep -o 'game-[0-9]*'` (und `|| true`, s. u.). | Test „three running games“ = 3; Mutationsprobe: alte Regex → 2 Tests rot |
| 5 | Pause-Timeout | `die` nach `HOST_STEPS_PAUSE_WAIT` (120 s). | Test „pause fails while a pass keeps running“ |
| R32 | Traefik-Recreate beim Drain | vor `up traefik`: wenn ein Game läuft und `com.docker.compose.config-hash` des Containers ≠ `docker compose config --hash traefik` → Abbruch, außer `--no-drain`. Lokal verifiziert, dass Label und `config --hash` identisch sind. README dokumentiert. | Tests (refused / --no-drain / unveränderter Hash / kein Game); D-03: Deploy B lief mit unverändertem Hash durch |
| R31 | CI-Name | Job-Name wieder exakt „Build & Test“. | – |
| R28 | Staging-Entrypoints | `GAME_BIND_N` aus render_env (staging/prod, N > instance_count → `127.0.0.1`, sonst leer); compose `TRAEFIK_ENTRYPOINTS_GAMEn_ADDRESS: ${GAME_BIND_n:-}:${GAME_PORT_n}`. Lokal und prod unverändert. Audit: staging außerhalb Loopback nur `*:9182`, 9183–9191 in der Loopback-Liste. | render_env-Tests; D-03-Audit „listeners outside loopback“ ok |
| R29 | Ops-Reload | `step_ops`: nach `up -d` `docker compose kill -s HUP prometheus alertmanager`; Loki-Restart nur bei geändertem sha256 von `ops/loki/config.yml` (`.state/loki-config.sha256`). | `test_host_steps.sh` (SIGHUP jedes Mal; kein Restart beim ersten Lauf und unverändert; Restart bei Änderung). Hinweis: „im Dry-Run“ als Stub-Test von host_steps umgesetzt, weil der deploy.sh-Dry-Run nur Schrittnamen druckt; ops-Pfad selbst weiterhin nie auf einer VM gelaufen. |
| R30 | age.pub | prod bricht vor jeder VM-Berührung ab, wenn `deploy/db/backup/age.pub` fehlt; staging weiter nur Warnung. | `test_deploy.sh`: „prod without age.pub“ refused, „staging … warning only“; prod-Reihenfolge jetzt aus einer Repo-Kopie mit Test-age.pub inkl. Backup-Units |

**Fehlschlag in dieser Runde (bleibt dokumentiert):** Der erste Boot-Lauf (RUN_ID 20261202T152631Z) hatte B-01…B-04 und beide F-10-Fälle PASS, aber **D-03 FAIL**: `nrun=$(running_count …)` brach unter `set -e`/pipefail ab, wenn kein Game lief (grep exit 1), also bei jedem Erst-Deploy. Mein Unit-Test hatte nur die Zählfunktion geprüft, nicht den kompletten App-Schritt. Behoben (`|| true`); `test_host_steps.sh` deckt jetzt den kompletten App-Schritt beim Erst-Deploy ab (dazu ist das Autoscaler-Env-Verzeichnis über `HOST_STEPS_ETC` überschreibbar). Rerun nur von D-03 (`CHECK_FILTER='^boot-d03' tests/check.sh boot`, cloud-init seitdem unverändert) → PASS (RUN_ID 20261202T154259Z). Beide Läufe stehen in `2026-12-02_D-03.txt` und INDEX.

**Verifikation:**
- `tests/check.sh unit` → `ALL PASSED (20261202T154724Z)` (neu: `PASS host-steps`).
- `tests/check.sh image --only` → `ALL PASSED (20261202T152542Z)`: build, hadolint, start-healthy 17 s, hardening, smoke-lobby, smoke-game-db, trivy-critical (das ist der fehlende Image-Lauf nach dem host-facts-Fix).
- `tests/check.sh boot` → B-01, B-02, B-03, F-10 ×2, B-04 PASS (20261202T152631Z); D-03 dort FAIL, nach dem Fix PASS (20261202T154259Z).
- shellcheck, actionlint, yamllint sauber; gitleaks (History + Evidence) clean.
- Aufgeräumt: keine `s2t-*`-Container, keine QEMU/Fake-Lobby-Prozesse, keine Test-Images.

**Neue/verbleibende Bedenken:**
- Beim gescheiterten Pull sind die Compose-Dateien des Bundles schon überschrieben (nur `.env` bleibt alt); bei inkompatiblen Compose-Änderungen könnte der Autoscaler mit alter `.env` + neuen Dateien scheitern. Lokal mit identischen Dateien geprüft.
- Die erste Staging-Auslieferung dieser Runde ändert die Traefik-Konfiguration (GAME_BIND) → braucht `--no-drain` oder eine Zeit ohne laufendes Spiel (gewolltes Verhalten von R32).
- Mit Workflow-Concurrency behält GitHub höchstens einen wartenden Lauf; ein neuerer Push ersetzt einen *wartenden* (nicht laufenden) Delivery-Lauf.
- ops-, db-prod- und app-prod-Pfad weiterhin nur per Dry-Run/Stub getestet.
