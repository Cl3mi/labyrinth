# Stage 2 presentation (17.12.2026)

`build.js` writes `../Praesentation_Stufe2.pptx` (German, 16:9, Stage 1 style).
Everything that still changes before the presentation lives in `values.json`:
requirement status, the target table Z1–Z8, RAM per VM, cost, open points.
Edit the JSON, never the `.pptx`: a rebuild overwrites it.

## Build

```sh
npm ci            # once; Node 20+
npm run build     # writes ../Praesentation_Stufe2.pptx
npm run build:qa  # same, with the hidden demo slide shown, to /tmp
```

Render to check it: `soffice --headless --convert-to pdf ../Praesentation_Stufe2.pptx`.

## Update on 13.12. (after the backup and the A-01 window)

1. Collect the values (read-only, VPN on):
   ```sh
   set -a; . ~/.config/team02/env; set +a
   OPS_SSH=team02-ops ./collect.sh
   ```
2. Write each value into INDEX and its evidence file first, then into `values.json`:

   | Value | Where in `values.json` | When it is final |
   |---|---|---|
   | R-05: a file under `prod/` | `anforderungen` "Storage (4)" → `erreicht: true`, `wie` without "offen"; `offen` last row | after the first nightly backup (03:xx) |
   | A-01 final | `zielwerte` Z8 `ergebnis` (drop "≈"), `erreicht`; `zielwerte_fussnote` | after 13.12. 20:00 (check UTC vs local in INDEX) |
   | K-01 billed | `kosten.nov` (Preise aus der Abrechnung; alle Summen der Kostenfolie werden daraus berechnet), `kosten.gemessen`; `anforderungen` "Kosten (11)" | once `quotaStatement` shows the days from 11.12. |
   | D-02, GD-01 | `anforderungen` "Dokumentation (10)" / "SRE-Grundlagen"; `offen` | when done |

3. Set `stand` to the date, `npm run build`, render, look at slides 2, 4, 10 and 12.

Counts on slide 2 ("x von 11 erreicht", "x von 8 Zielwerten") come from
`values.json`; no number is typed twice.

## Rules

- Every number on a slide carries its evidence ID; a value without an ID does not go in.
- Report what was measured (R51): corrected values only as context, as for Z8.
- Each value appears once: the target values live only in the table (slide 10);
  topic slides say how it works and point to "Z1…Z8".
- ★ marks what goes beyond the requirement; keep it for things that are, and only those.
