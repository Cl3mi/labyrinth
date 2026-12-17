# Sprechplan Stufe 2 (17.12.2026): 5 Sprecher:innen, ca. 14 min

Gesamt 17 Folien (eine ausgeblendet), ca. 14 min reine Sprechzeit, Rest für Übergaben und Fragen.
Jede Folie trägt oben rechts „Sprecher n“. Der volle Sprechtext steht in den Notizen der Folien
(Zeitangabe dort aus der Textlänge berechnet). Nichts ist doppelt: jeder Wert steht nur an einer Stelle.

| # | Sprecher:in | Folien | Zeit | Beweist (Anforderung der Aufgabe) |
|---|---|---|---|---|
| 1 | Einstieg und Ergebnis | 1 Titel · 2 Ergebnis auf einen Blick · 3 Architektur | ca. 2:15 | Überblick: 8 von 11 Anforderungen, 7 von 8 Zielwerten; Architektur (Pflichtteil des Berichts) |
| 2 | Infrastruktur | 4 Ressourcen und RAM · **5 Kosten (Herleitung)** · 6 IaC | ca. 2:45 | IaC (8), Kostenbewusstsein (11) |
| 3 | Auslieferung, Sicherheit, Daten | 7 Container und CI/CD · 8 Sicherheit und Datenschutz · 9 Storage und Wiederherstellung | ca. 3:00 | Container, CI/CD (7), Sicherheit (5), Datenschutz (6), Storage (4) |
| 4 | Betrieb und Grafana | 10 Observability · **11 Grafana Überblick** · **12 Grafana SLO** | ca. 2:45 | Observability (9), SRE-Grundlagen, Performance (2) |
| 5 | Nachweis und Fazit | 13 Verifikation (Zielwerte) · (14 Demo, ausgeblendet) · 15 Offene Punkte · **16 Was wir gelernt haben** · 17 Danke | ca. 3:00 | Verifikation, offene Punkte und Reflexion (Abschnitte 4 und 5 des Berichts) |

Die Folienzahl im PDF kann um eins abweichen (ausgeblendete Demo-Folie). Die Reihenfolge ist die
Gliederung der Aufgabe: Zielerreichung → Umsetzung → Architektur → Verifikation → Offene Punkte und Reflexion.

## Übergaben (ein Satz, steht auch in den Notizen)

1 → 2: „Wie das alles aus Code entsteht und was es kostet, zeigt [Name].“
2 → 3: „Wie neuer Code sicher in Produktion kommt und wie wir ihn absichern, zeigt [Name].“
3 → 4: „Was passiert, wenn trotzdem etwas ausfällt, und wie wir es sehen: [Name].“
4 → 5: „Ob wir unsere Ziele wirklich erreicht haben und was wir gelernt haben: [Name].“

## Zu klären im Team

- Namen den Sprecherrollen zuordnen (das Team hat sechs Mitglieder, es sprechen fünf).
- Wer die Demo (Folie 14, ausgeblendet) fährt, falls Zeit bleibt: Sprecher 5 (`../demo/DEMO.md`, nur Staging).

## Grafana-Screenshots (müssen noch gemacht werden)

Vorher: VPN an, in Grafana einloggen (`http://<s2-ip>:3000`, persönlicher Account, RUNBOOK §9).
Bildschirm in 16:9 (z. B. 1600×900), Browser-Zoom so, dass alle Panels sichtbar sind, kein Kiosk-Rand nötig.

| Datei in `screenshots/` | Dashboard | Zeitraum | Was drauf sein muss |
|---|---|---|---|
| `grafana-overview.png` | Labyrinth overview (`labyrinth-overview`) | Lasttest P-01, 12.12. 16:03–16:09 (alternativ letzte 6 h, wenn Spiele laufen) | Joinable now, Players online, Instanzen, Instanz-Tabelle, CPU/RAM je Container (ab ca. 18:06 am 12.12. wieder vorhanden, vgl. PM-01) |
| `grafana-slo.png` | Labyrinth SLO (`labyrinth-slo`) | Go-live bis heute | SLI-Wert, Error Budget, Burn Rate, Lücken im Graphen |

Danach: `npm run build` (liest die Dateien automatisch), Folien 11 und 12 ansehen. Fehlt eine Datei,
zeigt die Folie einen gestrichelten Platzhalter und `npm run build` meldet es.
Der SLI-Wert auf Folie 12 kommt aus `values.json` (Z8): vor dem Termin den aktuellen Wert eintragen,
er muss zum Screenshot passen.

Optional, wenn Zeit bleibt: ntfy-Push auf dem Handy (O-01) und der grüne GitHub-Lauf bis Prod (C-02) als
Rückfallebene für die Demo auf Folie 14.
