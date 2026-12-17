# Sprechtext Stufe 2 · Team 02 · 17.12.2026

Fünf Sprecher:innen, ca. 14,5 Minuten bei 140 Wörtern pro Minute (ruhiges Vorlesetempo); bei langsamerem Sprechen (130) sind es knapp 15,5, dann bitte die Kürzungen unten nutzen.
Folien: `../Praesentation_Stufe2.pptx`, Aufteilung: `SPRECHPLAN.md`.

**Ton:** So, als würdet ihr den Betreuern an einem Tisch erzählen, was ihr in den letzten Wochen gebaut habt:
ruhig, zugewandt, mit eigenen Worten und ohne Folienvorlesen. Der Text ist ausgeschrieben, wie man spricht,
Zahlen stehen so da, wie man sie sagt. Die kursiven Hinweise sind Regieanweisungen, nicht zum Sprechen.

## Der rote Faden

**Aus einer Hand-VM wurde ein System, das aus Code entsteht, sich selbst prüft und seine Behauptungen belegt.**

Wir erzählen eine Geschichte in fünf Kapiteln, jede Person eines. Jede:r knüpft im ersten Satz an das vorige
Kapitel an und stellt am Ende die Frage, die das nächste beantwortet:

| Sprecher | Kapitel | Übergabe-Frage |
|---|---|---|
| 1 | **Ergebnis und Bauplan** | Wie entsteht das alles, und was kostet es? |
| 2 | **Bauen** | Wie kommt eine Änderung sicher hinein? |
| 3 | **Ausliefern und Absichern** | Und wenn trotzdem etwas ausfällt: wie sehen wir das? |
| 4 | **Beobachten** | Haben wir unsere Ziele wirklich erreicht? |
| 5 | **Beweisen und Lernen** | Fragen |

**Drei Wörter in jedem Kapitel:** **Nachweis** (jede Zahl hat eine ID), **Zielwert** (Zielwert 1 bis 8, vorher
festgelegt) und **Stufe 1 gegen Stufe 2**. Sagt bei jeder Zahl den Zielwert oder die ID mit, das ist unser Beleg.

---

## Sprecher 1: Ergebnis und Bauplan (ca. 2:35)

### Folie 1 · Titel (ca. 0:35)

„Hallo zusammen, schön, dass ihr da seid. Wir sind Team 02 und erzählen euch heute, wie es mit unserem
Verrückten Labyrinth in der Cloud weitergegangen ist: Stufe 2, **Engineer it for the Cloud**.

Zur Erinnerung: In Stufe 1 lief der Spieleserver auf einer VM, die wir von Hand eingerichtet hatten. Das hat
funktioniert, war aber ein Einzelstück. Niemand außer uns hätte es nachbauen können, und wenn der Prozess
gehangen hätte, wir hätten es nicht gemerkt.

Deshalb wollten wir ein System, das **aus Code entsteht**, über eine **Pipeline ausgeliefert** wird und sich
**selbst überwacht**. Und wir wollten **belegen**, dass das stimmt. Dieser Geschichte folgen wir jetzt, in fünf
Kapiteln, jede Person eines.“

### Folie 2 · Ergebnis auf einen Blick (ca. 0:55)

*Zeigen auf: die zwölf Kacheln, dann die drei Zahlen unten.*

„Damit ihr wisst, wohin es geht, fangen wir mit dem Ergebnis an. Die Aufgabe nennt für Stufe 2 Container,
Infrastruktur als Code, Storage, Sicherheit und Datenschutz, CI/CD, Observability und Kostenbewusstsein.

**Acht von elf Anforderungen sind erreicht**, und das meinen wir streng: Es heißt, dass *jede* Prüfung dazu
bestanden ist. Drei Kacheln sind orange, nur teilweise erreicht: Kosten, SRE-Grundlagen und Dokumentation.
Gebaut ist alles, aber es fehlt jeweils noch ein Nachweis, etwa die echte Abrechnung oder der Runbook-Test
durch ein Teammitglied. Das sagen wir lieber offen, als es schönzurechnen.

Dazu haben wir uns **acht Zielwerte gesetzt, bevor wir irgendetwas gemessen haben**. Sieben sind erreicht, die
Tabelle sehen wir am Ende. Und der **Stern** auf den nächsten Folien markiert, was über die Anforderung
hinausgeht.“

### Folie 3 · Architektur (ca. 1:10)

*Zeigen auf: die vier VMs in der Mitte, dann oben GitHub, rechts den Object Storage.*

„So ist das Ganze aufgebaut. In der Mitte unser **neues Netz** mit einer eigenen öffentlichen IP, die nur über
das VPN erreichbar ist. Darin **vier VMs mit je einer klaren Aufgabe**.

**ops** ist die Schaltzentrale: Pipeline-Runner, Monitoring und unser Zugang per SSH. **app-staging** ist die
Probebühne, auf der jede Änderung zuerst landet. **app-prod** ist das, was die Spieler sehen, mit Traefik
davor und bis zu zehn Spielcontainern dahinter. Und **db-prod** ist die Datenbank, absichtlich ohne
öffentlichen Port.

Oben ist GitHub, wo jedes Image gebaut und geprüft wird, rechts der Object Storage mit dem Zustand der
Infrastruktur und den Backups. Und die alte Stufe-1-VM ist seit dem 12.12. nur noch als Snapshot geparkt.

Das ist die Landkarte. **Wie das alles aus Code entsteht und was es kostet, erzählt euch jetzt [Name].**“

---

## Sprecher 2: Bauen (ca. 2:50)

### Folie 4 · Ressourcen, RAM und Kosten (ca. 0:40)

„Danke. Der wichtigste Satz zu dieser Karte: **Alles, was ihr gerade gesehen habt, entsteht aus Code.**
Konkret aus OpenTofu.

Beim Thema Kosten war uns wichtig, Größen zu messen statt zu schätzen. Rechts seht ihr den Lasttest mit vierzig
Spielern: Ein Spielcontainer braucht höchstens 146 Megabyte, und die Produktions-VM nutzt nur etwa die Hälfte
ihres Arbeitsspeichers. Deshalb reichen uns vier Gigabyte für zehn Spiele, mehr haben wir gar nicht bestellt.

Und weil Stufe 2 läuft, haben wir die alte VM geparkt: Snapshot behalten, Maschine gelöscht. Was uns das
spart, rechnen wir gleich vor.“

### Folie 5 · Kosten (ca. 1:05)

*Zeigen auf: die orangen Zeilen, dann die Summe unten.*

„Eine Kostenzahl ist nur etwas wert, wenn man sie nachrechnen kann. Deshalb zeigen wir die Herleitung.

**Gemessen** haben wir Stufe 1: Die Abrechnung für den ganzen November nennt 47,11 Euro für die VM, 3,11 für
die IP und 8,84 für das Volume, zusammen **59,06 Euro im Monat**. Das ist unsere einzige echte Preisbasis, denn
die Plattform bietet Teams keine Preisliste zum Abfragen.

Für Stufe 2 übertragen wir diese Preise auf unsere Größen. Die Produktions-VM ist so groß wie die alte und
kostet gleich viel. Bei den kleineren VMs setzen wir den Preis **anteilig nach Arbeitsspeicher** an. Das ist
eine **Annahme**, deshalb steht es orange.

Heraus kommen **etwa 150 Euro im Monat**. Hätten wir Stufe 1 weiterlaufen lassen, wären es gut 209, deshalb ist
sie geparkt. Sobald die Plattform die Tage seit dem Go-live abgerechnet hat, tauschen wir die Schätzung gegen
den echten Wert. Genau deshalb steht Kosten erst auf ‚teilweise erreicht‘.“

### Folie 6 · Infrastructure as Code (ca. 1:15)

*Zeigen auf: links die sechs Schritte, rechts die 1:32 Minuten.*

„Jetzt zum Herzstück: **Infrastruktur als Code.** In Stufe 1 haben wir noch alles in der Weboberfläche
zusammengeklickt. Jetzt beschreiben OpenTofu und cloud-init das komplette System in Dateien. Links seht ihr den
Ablauf jedes Applies. Am Ende steht ein Plan, der sagt: ‚Keine Änderungen‘. Code und Cloud sind deckungsgleich.

Zwei Dinge gehen über die Anforderung hinaus. Ein Skript bricht ab, wenn ein Plan etwas löschen will, das
niemand freigegeben hat. Und weil Stufe 1 im selben Projekt weiterlief, haben wir sie vor und nach jedem Apply
festgehalten: Sie war jedes Mal unverändert.

Rechts der Beweis, dass es reproduzierbar ist: Wir haben eine VM per Code-Änderung ersetzt, die Daten
blieben erhalten, es dauerte **1:32 Minuten**. Die Cloud-VMs booten wir vorher übrigens lokal in QEMU mit
denselben Startdaten, um Fehler schon am Laptop zu finden.

So entsteht das System. **Wie neuer Code sicher nach Produktion kommt und wie wir ihn absichern, erzählt euch
jetzt [Name].**“

---

## Sprecher 3: Ausliefern und Absichern (ca. 3:00)

### Folie 7 · Container und Auslieferung (ca. 1:00)

*Zeigen auf: die Pipeline von links nach rechts.*

„Danke. Die Infrastruktur steht, jetzt muss unsere Anwendung hinein. In Stufe 1 haben wir ein JAR gebaut und von
Hand kopiert. Jetzt nimmt **jede Änderung denselben Weg**.

Sie beginnt mit einem **Pull Request**, der ein Review und grüne Checks braucht, das erzwingt GitHub. Dann wird
gebaut, getestet und gescannt, und das Image geht in die Registry. Ab dort reichen wir nur noch den **Digest**
weiter, einen Fingerabdruck des Images. So läuft auf Produktion exakt das, was vorher geprüft wurde.

**Staging** wird automatisch ausgeliefert und mit einem echten Spiel geprüft. **Produktion** bekommt die
Änderung erst, wenn im Code ‚live‘ steht, und jede Instanz wartet, bis ihr laufendes Spiel zu Ende ist.

Der **Rollback** ist derselbe Weg mit dem vorherigen Digest. Wir haben ihn gemessen, das ist Zielwert 5: zwei
Minuten acht, das Ziel waren unter fünf.

Eine Besonderheit am Rande: Der Runner sitzt auf unserer ops-VM, weil GitHubs Runner nicht ins VPN kommen. Weil
er den Deploy-Schlüssel hat, verbietet ein Test, dass dort je Code aus einem Pull Request läuft.“

### Folie 8 · Sicherheit und Datenschutz (ca. 0:55)

*Zeigen auf: links die vier Karten, rechts Datenschutz.*

„Wir liefern also kontrolliert aus. Und wie sicher ist es? Beim Wettbewerb werden andere Gruppen unseren
Server ausprobieren, damit haben wir fest gerechnet. Deshalb begrenzt Traefik die Verbindungen **je Quell-IP**.
Wir haben es mit zweihundert Verbindungen von einer IP getestet: Angenommen werden **fünf**, das ist
Zielwert 7.

Die Datenbank hat **keinen öffentlichen Port**. Trivy findet **null kritische** Lücken im Image, und es liegen
**keine Secrets** in Git oder im Infrastruktur-Zustand.

Rechts der **Datenschutz**, mit einer einfachen Idee: Was man nicht speichert, kann man nicht verlieren.
Spielernamen haben wir in Stufe 1 nur geschrieben, nie gelesen, also speichern wir sie nicht mehr. Der Beweis:
ein Spiel mit ‚Alice‘ und ‚Bob‘ auf Produktion, danach **null Treffer** in den Logs.“

### Folie 9 · Storage und Wiederherstellung (ca. 1:05)

*Zeigen auf: oben die Backup-Kette, unten den Zeitstrahl.*

„Und wenn trotzdem etwas schiefgeht? In Stufe 1 lag der Spielstand nur im Arbeitsspeicher, ein Absturz
beendete das Spiel. Jetzt liegt er in **Postgres auf einer eigenen VM**.

Oben die **Sicherungskette**: Jede Nacht gibt es einen verschlüsselten Dump, der private Schlüssel liegt nie auf
einer VM. Abgelegt wird mit **Object Lock**, also vierzehn Tage unlöschbar, auch für uns. Das haben wir
probiert, Antwort: Zugriff verweigert. Den **Restore** vom Laptop haben wir geübt: **fünfzehn Sekunden**, das ist
Zielwert 4.

Unten ein Absturz **mitten im Spiel**: Docker startet den Server neu, nach etwa **sieben Sekunden** ist er
wieder da, das ist Zielwert 2. Die Clients verbinden sich von allein, und **dasselbe Spiel läuft weiter**.

Es ist abgesichert, und es erholt sich. **Aber woher wissen wir, dass etwas nicht stimmt? Das erzählt euch
jetzt [Name].**“

---

## Sprecher 4: Beobachten (ca. 2:50)

### Folie 10 · Observability und SRE-Grundlagen (ca. 1:00)

*Zeigen auf: die Alarmkette oben, dann die drei Karten rechts.*

„Danke. Bei Observability war unser Leitgedanke: **Der Alarm soll kommen, bevor sich jemand beschwert.** In
Stufe 1 hätte niemand gemerkt, wenn ein Prozess hängt. Jetzt sammeln Prometheus und Loki Metriken und Logs, der
Alertmanager entscheidet, wann es ernst wird, und über ntfy kommt eine **Push-Nachricht aufs Handy**. Das dauert
unter zwei Minuten, Zielwert 6.

Besonders wichtig ist uns unsere **Probe**: Sie prüft nicht nur, ob ein Port offen ist, sondern macht einen
echten Handshake mit dem Spiel. Ein Port-Check wäre auch grün, wenn dahinter das Spiel längst tot ist.

Dazu kommen die **SRE-Grundlagen**: ein Verfügbarkeitsziel mit Error Budget, also einem Vorrat an erlaubtem
Ausfall, Alarme darauf, wie schnell dieser Vorrat schmilzt, und für jeden Alarm ein Kapitel im Runbook, damit
auch Fremde wissen, was zu tun ist.

Wir haben unsere Messung sogar auf die Probe gestellt: Auf Staging haben wir **absichtlich** 302 Sekunden
Ausfall ausgelöst. Erwartet 0,748, gemessen 0,75. Die Messung erkennt Fehler wirklich.“

### Folie 11 · Grafana: Betrieb im Überblick (ca. 0:50)

*Zeigen auf: obere Kennzahlen, dann die Instanz-Tabelle.*

„So sieht das im Alltag aus: unser **Betriebs-Dashboard**, der Screenshot ist von Produktion.

Oben sieht man, was ein Spieler spürt: Kann man gerade beitreten, wie viele Spieler sind online, wie viele
Instanzen laufen. Rechts oben die Alarme. Aktiv sind zwei, und das sind die Burn-Rate-Alarme von unseren
**eigenen Lasttests**. Sie haben also getan, wofür wir sie gebaut haben.

Darunter steht jede Instanz einzeln: Läuft sie, ist sie gesund, antwortet der Handshake, ist sie in der
Lobby? Das ist die Probe von eben, sichtbar gemacht. Weiter unten gibt es CPU und Arbeitsspeicher je
Container, daher stammen auch unsere 146 Megabyte.

Und das Dashboard liegt **als Code im Repository**. Niemand hat es von Hand zusammengeklickt.“

### Folie 12 · Grafana: SLO und Error Budget (ca. 1:00)

*Zeigen auf: die große Zahl, dann Error Budget und Burn Rate.*

„Das zweite Dashboard zeigt unser **Verfügbarkeitsziel**. Links der Wert der letzten vier Tage: **99,7
Prozent**, unser Ziel liegt bei 99,5.

Dazu müssen wir ehrlich sein: Der Zwischenstand aus unserem Nachweis vom 13. Dezember lag noch bei 98,9 und
damit **darunter**. Das lag an uns, nämlich an unseren Last- und Neustart-Tests direkt nach dem Go-live, die
man im Graphen als Lücken sieht. Je länger die Messung läuft, desto weniger zählen sie.

Daneben das **Error Budget**, also wie viel Ausfall wir uns noch leisten dürfen, und die **Burn Rate** über eine
und sechs Stunden. Auf ihr beruhen die Alarme, sie reagieren auf echte Probleme statt auf jeden Ausreißer.

Damit sehen wir jederzeit, wie es dem System geht. **Ob wir unsere Ziele damit wirklich erreicht haben und was
wir gelernt haben, erzählt euch jetzt [Name].**“

---

## Sprecher 5: Beweisen und Lernen (ca. 3:15)

### Folie 13 · Verifikation der Zielwerte (ca. 1:05)

*Zeigen auf: die Spalte „Ergebnis“, dann die letzte Zeile.*

„Danke. Jetzt der Teil, der uns am wichtigsten ist: der **Beweis**. Das sind die acht Zielwerte, die wir uns
**vor dem ersten Test** gesetzt haben. Zu jedem gibt es einen konkreten Test, und das Bestehenskriterium stand
im Nachweisverzeichnis, bevor der Test zum ersten Mal lief. Wo möglich gab es eine **Negativkontrolle**, also
einen absichtlichen Fehler, den der Test erkennen muss. Fehlgeschlagene Läufe haben wir nicht gelöscht.

Die Ergebnisse, größtenteils schon bekannt: Antwortzeit **48 Millisekunden** bei erlaubten 200. Absturz
behoben nach **sieben Sekunden**. Neustart bis zur Lobby **51 Sekunden**. Restore **15 Sekunden**, Rollback **zwei
Minuten acht**, Alarm aufs Handy **unter 96 Sekunden**, und **fünf** Verbindungen je IP.

**Sieben von acht Zielwerten sind erreicht.** Die Verfügbarkeit führen wir bewusst als **nicht erreicht**: Der
Zwischenstand vom 13. Dezember lag mit 98,93 Prozent unter dem Ziel. Die aktuellen Dashboard-Werte liegen
darüber, das habt ihr gesehen. Als Nachweis tragen wir sie aber erst ein, wenn die Messung abgeschlossen ist.
Ein Kriterium ändert man nicht nachträglich, nur weil das Ergebnis besser aussieht.

Und wir nennen die Grenzen: Zielwert 1 haben wir von einem Laptop gemessen statt von zweien, Zielwert 3 in
einem Lauf statt in dreien.“

### Folie 15 · Offene Punkte und Risiken (ca. 0:35)

*Hinweis: Die Demo-Folie 14 ist ausgeblendet und wird übersprungen.*

„Was ist noch offen? Zuerst die gute Nachricht: Zwei Punkte, die wir in Stufe 1 angekündigt hatten, sind
**gelöst**. Der Spielstand liegt in Postgres, und hängende Prozesse erkennt die Probe.

Offen sind drei Dinge. Die Verfügbarkeit, über die wir gerade gesprochen haben. Lobby-Squatting und
Nachrichtenfluten in einer offenen Verbindung: Dagegen hilft ohne Änderung am Spielcode nur das CPU-Limit, das
nehmen wir **bewusst in Kauf**. Und ein paar Nachweise fehlen noch: Runbook-Test, Game Day und die echte
Abrechnung.“

### Folie 16 · Was wir gelernt haben (ca. 1:20)

*Zeigen auf: die fünf Zeilen der Reihe nach.*

„Zum Schluss, was wir **mitnehmen**. Fünf Erkenntnisse, hinter jeder steckt ein Nachweis.

**Erstens: früh in die Cloud gehen.** Wir hatten alles lokal getestet, und trotzdem ist der erste echte Apply
an drei Stellen gescheitert, die man nur in der Cloud sieht. Seitdem booten wir die VMs vorher lokal mit
denselben Startdaten.

**Zweitens: auch Monitoring kann blind sein.** Unser Container-Monitoring zeigte in der Cloud anderthalb
Stunden nichts an, weil die VMs ein neueres Docker hatten als unsere Laptops. Aufgefallen ist es nur, weil
wir von Hand nachgeschaut haben. Seitdem gibt es einen Alarm, der fehlende Metriken meldet.

**Drittens: jede Messung braucht eine Negativkontrolle.** Erst der absichtliche Ausfall hat gezeigt, dass wir
dem Messwert trauen können.

**Viertens: Tests auf Produktion kosten Error Budget.** Das muss man einplanen, und es ist der Grund für unseren
schwachen Zwischenstand.

**Fünftens: Kriterien vorher festlegen** und Ergebnisse nachher nicht umdeuten.

Rückblickend haben wir gebaut, ausgeliefert, abgesichert, beobachtet und belegt. Aus einer Hand-VM ist ein
System geworden, das aus Code entsteht, sich selbst prüft und seine Behauptungen belegt.

Vielen Dank fürs Zuhören, wir freuen uns auf eure Fragen!“

### Folie 17 · Danke / Fragen (Rest)

*Auf der Folie bleiben. Antworten bei Rückfragen, sinngemäß und locker:*

- **Warum kein TLS?** Dafür braucht es einen DNS-Namen. Den haben wir nicht, deshalb haben wir es bewusst auf
  Stufe 3 verschoben.
- **Warum Docker Compose und nicht Kubernetes?** Die Plattform bietet keinen Kubernetes-Dienst, und ein Host
  je Rolle reicht für Stufe 2.
- **Warum keine Pflicht-Reviewer für Prod?** Freigabe ist der geprüfte, gemergte Pull Request plus das Wort
  ‚live‘ im Code. Das ist nachvollziehbar und testbar.
- **Warum liegt Zielwert 8 unter dem Ziel?** Wegen unserer eigenen Tests auf Produktion. Wir berichten den
  gemessenen Wert, einen Messfehler haben wir gefunden und behoben.
- **Wie kommt Stufe 1 zurück?** Aus der Vorlage `team02-game-01-park-20261212`, die Anleitung steht im Runbook.
- **Wo sind die Nachweise?** Im Ordner `cloud-project/stufe2/evidence`. Jede ID auf den Folien steht dort.

---

## Optional: Demo (Folie 14, ausgeblendet, ca. 1:30 zusätzlich)

Nur einblenden, wenn VPN und Zeit es erlauben, **nur Staging, nie Prod** (Ablauf in `../demo/DEMO.md`, vorher
`demo/two_clients.sh --check`). Sprecher 5, zwischen Folie 13 und 15:

„Das zeigen wir euch am liebsten live. Zwei Clients sind im selben Spiel, jetzt lassen wir den Spielserver
abstürzen. (Befehl ausführen.) Gleich seht ihr: Nach etwa sieben Sekunden verbinden sich beide Clients von
allein wieder, und das Spiel geht genau dort weiter, wo es stand.“

Zeitbudget: Mit Demo ca. 16 Minuten (zu lang), ohne ca. 14,5. Wenn es knapp wird, fällt zuerst die Demo weg.

## Wenn es eng wird (Kürzungen, in dieser Reihenfolge)

1. Demo weglassen (schon ausgeblendet).
2. Sprecher 2, Folie 4: nur die beiden Kernsätze (Größen gemessen, Stufe 1 geparkt).
3. Sprecher 3, Folie 7: den Absatz „Eine Besonderheit am Rande …“ weglassen.
4. Sprecher 4, Folie 10: den Absatz zur Messung mit dem absichtlichen Ausfall weglassen (steht noch einmal
   bei den Erkenntnissen von Sprecher 5).

## Vor dem Auftritt prüfen

- Die Namen bei den vier Übergaben einsetzen (Sprecher 1 bis 4).
- Eine Probe mit Stoppuhr: Jede Person sollte bei 2:30 bis 3:20 liegen, zusammen höchstens 15 Minuten.
- **Folie 11:** Der Screenshot zeigt „Joinable now: NO“. Wer sie spricht, sagt vorher, dass man das Ende des
  Lasttest-Fensters sieht, oder der Screenshot wird mit „Last 6 hours“ neu gemacht.
- **Zielwert 8:** Der Text auf Folie 12, 13 und 15 ist abgestimmt (Zwischenstand 98,93 %, aktuell 99,7 % im
  Dashboard, formal noch „nicht erreicht“). Wird der Endwert vorher als Nachweis A-01 eingetragen und Z8 in
  `values.json` geändert, müssen Sprecher 4 (Folie 12) und Sprecher 5 (Folie 13 und 15) den Satz anpassen.
