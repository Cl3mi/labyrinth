# Demo Stufe 2 (17.12., 15 min inkl. Folien)

Entwurf vom 12.12. Jeder Live-Schritt hat eine **Aufzeichnung als Rückfallebene**
(VPN oder Plattform können ausfallen); die Clips vorher aufnehmen und auf dem
Präsentations-Laptop lokal ablegen. Voraussetzungen: VPN verbunden, Env-Datei
geladen (`set -a; . ~/.config/team02/env; set +a`), Grafana im Browser angemeldet
(`http://172.16.20.22:3000`), ntfy-App auf einem Handy mit dem Team-Topic,
`demo/two_clients.sh --check` grün. **Keine Last- oder Ausfalltests auf Prod**
während der Präsentation: nur Staging.

| Zeit | Schritt | Live | Rückfallebene (Clip / Screenshot) |
|---|---|---|---|
| 0:00–2:00 | Architektur | Folie 3 (`architektur_stufe2.png`) | – |
| 2:00–4:30 | Auslieferung | GitHub → Actions → letzter Delivery-Lauf auf `cloud-project`: Build/Trivy → Staging → Verify → `prod-gate` → Prod; dann `deploy/envs/prod.json` (`live`) zeigen | Clip: ein kompletter Lauf (Zeitraffer) |
| 4:30–7:30 | Absturz und Alarm | Zwei Clients auf `Team02 Staging #1` (`demo/two_clients.sh`), Spiel starten; in einem Terminal den Spielserver abstürzen lassen (RUNBOOK §8 Step 4a, `kill -SEGV 1`); die Clients verbinden sich neu, das Spiel geht weiter (~7 s, F-11). Danach Hänger (Step 4b): `GameInstanceDown` kommt nach ~1,5 min aufs Handy (Handy unter die Dokumentenkamera / Screenshot) | Clip: Absturz + Wiederverbindung; Screenshot der ntfy-Nachricht |
| 7:30–9:30 | Wiederherstellung | Evidenz R-03 (Fingerprints vorher/nachher, 15 s) und S-18 (Löschversuch auf die gesperrte Sicherung → `AccessDenied`) zeigen; optional live: `aws … s3api delete-object --version-id …` → Fehler | Screenshot der beiden Ausgaben |
| 9:30–11:30 | Zielerreichung | Folie mit der Zieltabelle (Kapitel 1), Messwerte mit IDs | – |
| 11:30–13:00 | Offene Punkte, Ausblick Stufe 3 | Folie: A-01 ehrlich erklärt, offene Nachweise, Stufe 3 (Spiel über mehrere Instanzen) | – |
| 13:00–15:00 | Puffer / Fragen | | |

## Befehle für Schritt „Absturz und Alarm“ (nur Staging)

```sh
# Ein Terminal, ssh-Konfiguration aus infra/README.md
ssh team02-app-staging 'sudo docker exec "$(sudo docker ps -q --filter label=com.docker.compose.service=game-1)" bash -c "kill -SEGV 1"'
# Hänger für den Handy-Alarm (danach unbedingt zurücksetzen):
ssh team02-app-staging sudo systemctl stop labyrinth-autoscaler.timer
ssh team02-app-staging 'sudo docker kill --signal=STOP "$(sudo docker ps -q --filter label=com.docker.compose.service=game-1)"'
# … Handy zeigt GameInstanceDown staging …
ssh team02-app-staging 'sudo docker kill --signal=CONT "$(sudo docker ps -q --filter label=com.docker.compose.service=game-1)"'
ssh team02-app-staging sudo systemctl start labyrinth-autoscaler.timer
```

Probe vorher am 16.12. mit Stoppuhr; die Zeiten oben sind Zielzeiten.
