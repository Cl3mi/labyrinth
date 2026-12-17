# Folien Stufe 2 – Gliederung (Entwurf 12.12.)

Ca. 10 Folien für 15 min inkl. Demo (`DEMO.md`). Quelle jeder Aussage in
Klammern; Zahlen aus `evidence/INDEX.md`, keine Zahl ohne ID.

1. **Titel** – Stufe 2: Engineer it for the Cloud · Team 02 · 17.12.2026
2. **Auftrag und Ergebnis in einem Satz** – containerisiert, per IaC bereitgestellt,
   überwacht, Staging → Prod, gesicherte DB; produktiv seit 12.12., neben der
   unveränderten Stufe 1 (I-05)
3. **Architektur** – `architektur_stufe2.png`; 4 VMs, eigenes Netz, nur VPN-Ports
   22/3000/9082–9091/9182 (S-13, S-20); RAM-Budget 12 GB voll genutzt
4. **Infrastructure as Code** – OpenTofu + cloud-init, Plan-Guard, State
   verschlüsselt in S3; `tofu plan` = keine Änderung nach jedem Apply (I-02);
   VM-Ersetzung mit Datenerhalt in 1:32 min (I-03); zwei Provider-Fehler umgangen
5. **Auslieferung** – GitHub Actions: Build, Tests, Trivy, Push per Digest →
   Staging → Verify → Prod nur mit `live`; Merge nur mit Review + grünen Checks
   (C-02, C-03, S-22) → Demo
6. **Sicherheit und Datenschutz** – IP-Limits (5 von 200, S-11), Härtung, keine
   Secrets im Repo/State (S-21), keine Spielernamen gespeichert oder in Logs
   (G-01, G-02)
7. **Wiederherstellbarkeit** – Absturz → 7 s (F-11), Restore 15 s (R-03), Backups
   unlöschbar 14 Tage (S-18), Snapshot-Kopie (R-06), Neustart 51 s (F-21) → Demo
8. **Beobachtbarkeit und SRE** – Prometheus/Grafana/Loki, Alarm aufs Handy (O-01),
   SLO 99,5 % mit Burn-Rate-Alarmen; A-01 ehrlich: Messwert unter Ziel wegen
   eigener Tests, Messfehler gefunden und behoben; Postmortem cAdvisor
9. **Leistung und Kosten** – p95 48 ms bei 40 Spielern (P-01), kein Bruchpunkt
   unterhalb der Zulassungsgrenze (P-04); Stufe 1 59 €/Monat, Stufe 2 ~150 €/Monat
   geschätzt (K-01)
10. **Zieltabelle** – Kapitel 1 des Berichts (erreicht / teilweise)
11. **Was wir gelernt haben** – lokale Tests ersetzen den frühen Cloud-Durchstich
    nicht (drei Fehler erst in der Cloud sichtbar); Messungen brauchen
    Negativkontrollen; offene Punkte und Ausblick Stufe 3

Screenshots, die vorher gemacht werden müssen: GitHub-Lauf bis Prod, Grafana
Übersicht + SLO-Dashboard, ntfy-Push auf dem Handy, `tofu plan` „No changes“,
Trivy/CodeQL-Ergebnis.
