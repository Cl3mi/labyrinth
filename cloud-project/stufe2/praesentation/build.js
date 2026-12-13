// Builds Praesentation_Stufe2.pptx (Team 02, Stufe 2, 17.12.2026) in the format of the
// Stage 1 deck. Values that still change live in values.json; see README.md.
//   node build.js [out.pptx]      (SHOW_ALL=1 also shows the hidden demo slide)
const fs = require("fs");
const path = require("path");
const pptxgen = require("pptxgenjs");
const JSZip = require("jszip");
const React = require("react");
const ReactDOMServer = require("react-dom/server");
const sharp = require("sharp");
const fa = require("react-icons/fa");

const HERE = __dirname;
const OUT = process.argv[2] || path.join(HERE, "..", "Praesentation_Stufe2.pptx");
const ARCH = path.join(HERE, "..", "architektur_stufe2.png");
const V = JSON.parse(fs.readFileSync(path.join(HERE, "values.json"), "utf8"));

// Same theme as the Stage 1 deck
const THEME = {
  head: "Arial", body: "Calibri",
  colors: {
    dk1: "1B232B", lt1: "FFFFFF", dk2: "22313F", lt2: "EEF2F5",
    accent1: "E0A526", accent2: "2E8B57", accent3: "D9822B",
    accent4: "3B6E8F", accent5: "8A9BA8", accent6: "C0392B",
    hlink: "3B6E8F", folHlink: "8A9BA8",
  },
};
const HEX = THEME.colors;

const pres = new pptxgen();
pres.layout = "LAYOUT_WIDE"; // 13.333 x 7.5, like Stage 1
pres.theme = { headFontFace: THEME.head, bodyFontFace: THEME.body };
pres.title = "Stufe 2: Engineer it for the Cloud";
pres.author = "Team 02";
pres.company = "MCI Master DiBSE";
const C = pres.SchemeColor;

const W = 13.333, M = 0.6, CW = W - 2 * M;
const FOOT = "Team 02 · Stufe 2: Engineer it for the Cloud · 17.12.2026";

// ---------- layouts ----------
const titlePh = (color) => ({
  placeholder: {
    options: { name: "title", type: "title", x: M, y: 0.3, w: CW, h: 0.8, fontSize: 32, bold: true, color, align: "center", valign: "middle", margin: 0, fontFace: THEME.head },
    text: "",
  },
});
const footer = { text: { text: FOOT, options: { x: M, y: 7.0, w: 8, h: 0.3, fontSize: 10, color: C.accent5, margin: 0 } } };
const slideNumber = { x: 12.23, y: 7.0, w: 0.5, h: 0.3, fontSize: 10, color: C.accent5, align: "right", margin: 0 };
pres.defineSlideMaster({ title: "Titel", background: { color: C.text2 }, objects: [] });
pres.defineSlideMaster({ title: "Inhalt", background: { color: C.background1 }, objects: [titlePh(C.text1), footer], slideNumber });
pres.defineSlideMaster({ title: "Inhalt dunkel", background: { color: C.text2 }, objects: [titlePh(C.background1), footer], slideNumber });

// ---------- helpers ----------
const iconCache = {};
async function icon(name, hex) {
  const key = name + hex;
  if (iconCache[key]) return iconCache[key];
  const Comp = fa[name];
  if (!Comp) throw new Error("unknown icon " + name);
  const svg = ReactDOMServer.renderToStaticMarkup(React.createElement(Comp, { color: "#" + hex, size: 256 }));
  const buf = await sharp(Buffer.from(svg)).resize(256, 256).png().toBuffer();
  return (iconCache[key] = "image/png;base64," + buf.toString("base64"));
}
async function iconCircle(s, name, x, y, d, fill = C.accent1, iconHex = "FFFFFF", obj = "Icon") {
  s.addShape(pres.shapes.OVAL, { x, y, w: d, h: d, fill: { color: fill }, line: { type: "none" }, objectName: obj + " Kreis" });
  const i = d * 0.52;
  s.addImage({ data: await icon(name, iconHex), x: x + (d - i) / 2, y: y + (d - i) / 2, w: i, h: i, altText: obj, objectName: obj });
}
function card(s, x, y, w, h, fill = C.background2, obj = "Karte") {
  s.addShape(pres.shapes.ROUNDED_RECTANGLE, { x, y, w, h, rectRadius: 0.08, fill: { color: fill }, line: { type: "none" }, objectName: obj });
}
// keep numbers with their units and operators on one line
const NBSP = " ";
const nb = (x) => x
  .replace(/([<≤≥×≈~→]) /g, "$1" + NBSP)
  .replace(/(\d) (?=(s|ms|min|h|%|€|GB|MiB|Tage|×|\/|CRITICAL)(\W|$))/g, "$1" + NBSP);
function t(s, text, o) {
  text = typeof text === "string" ? nb(text) : text.map((r) => ({ text: nb(r.text), options: r.options }));
  s.addText(text, Object.assign({ isTextBox: true, margin: 0, fontSize: 14, color: C.text1, valign: "top" }, o));
}
function slide(master, sectionTitle, title, notes) {
  const s = pres.addSlide({ masterName: master, sectionTitle });
  if (title) s.addText(title, { placeholder: "title" });
  if (notes) s.addNotes(notes);
  return s;
}
// ★ marks what goes beyond the requirement (legend on slide 2 and on every slide that uses it)
async function star(s, x, y, obj) {
  s.addImage({ data: await icon("FaStar", HEX.accent1), x, y, w: 0.22, h: 0.22, altText: "über die Anforderung hinaus", objectName: "Stern " + obj });
}
async function starLegend(s, dark = false) {
  await star(s, 9.15, 6.66, "Legende");
  t(s, "über die Anforderung hinaus", { x: 9.43, y: 6.62, w: 3.3, h: 0.3, fontSize: 11, color: dark ? C.accent5 : C.accent5, valign: "middle" });
}
// "Entscheidung: …" line at the bottom of a topic slide (reason and price)
function decision(s, text, y = 6.2) {
  t(s, [{ text: "Entscheidung: ", options: { bold: true } }, { text, options: {} }], { x: M, y, w: 8.4, h: 0.42, fontSize: 13, italic: true, color: C.accent4, valign: "middle" });
}
function chevron(s, x, y, i) {
  return icon("FaChevronRight", HEX.accent5).then((d) => s.addImage({ data: d, x, y, w: 0.16, h: 0.16, altText: "weiter", objectName: "Pfeil " + i }));
}
const N = (teil, zeit, text) => `Teil ${teil} · ca. ${zeit} min\n${text}`;
const SEC = ["Ergebnis", "Architektur und Betrieb", "Umsetzung je Anforderung", "Verifikation", "Offene Punkte und Ausblick"];
const zw = Object.fromEntries(V.zielwerte.map((z) => [z.nr, z]));
const nOk = V.zielwerte.filter((z) => z.erreicht).length;
const req = V.anforderungen.slice(0, -1); // without "Stufe 1 geschützt"
const nReq = req.filter((r) => r.erreicht).length;

// Own theme patch (colors + fonts), so the build needs nothing outside this folder
async function applyTheme(file) {
  const zip = await JSZip.loadAsync(fs.readFileSync(file));
  const part = "ppt/theme/theme1.xml";
  let xml = await zip.file(part).async("string");
  const c = THEME.colors;
  const sys = (n, v) => `<a:${n}><a:srgbClr val="${v}"/></a:${n}>`;
  const scheme = `<a:clrScheme name="Team02 Cloud">${["dk1", "lt1", "dk2", "lt2", "accent1", "accent2", "accent3", "accent4", "accent5", "accent6", "hlink", "folHlink"].map((k) => sys(k, c[k])).join("")}</a:clrScheme>`;
  xml = xml.replace(/<a:clrScheme[\s\S]*?<\/a:clrScheme>/, scheme)
    .replace(/(<a:majorFont>\s*<a:latin typeface=")[^"]*/, `$1${THEME.head}`)
    .replace(/(<a:minorFont>\s*<a:latin typeface=")[^"]*/, `$1${THEME.body}`);
  zip.file(part, xml);
  for (const name of Object.keys(zip.files)) if (zip.files[name].dir) delete zip.files[name];
  fs.writeFileSync(file, await zip.generateAsync({ type: "nodebuffer", compression: "DEFLATE" }));
}

(async () => {
  // ================= 1 Titel =================
  pres.addSection({ title: SEC[0] });
  {
    const s = slide("Titel", SEC[0], null, N(1, "0:20",
      "Begrüßung. Stufe 1 hat den Spieleserver auf eine per Hand eingerichtete VM gebracht. In Stufe 2 haben wir daraus ein System gemacht, das aus Code entsteht, über eine Pipeline ausgeliefert wird, seine Daten sichert und sich selbst überwacht. Wir gehen die Anforderungen der Reihe nach durch: jeweils was wir gebaut haben, warum, und wie wir es geprüft haben. Wir sprechen zu sechst, jede:r einen Teil."));
    t(s, "Engineer it for the Cloud", { x: 0.6, y: 2.0, w: 8.6, h: 1.0, fontSize: 44, bold: true, color: C.background1, fontFace: THEME.head, valign: "middle" });
    t(s, "Stufe 2 · Das Verrückte Labyrinth: containerisiert, per Code gebaut, überwacht", { x: 0.6, y: 3.05, w: 8.6, h: 0.5, fontSize: 18, color: C.accent1 });
    t(s, "Team 02 · Miralem Djedovic, Fabian Egger, Clemens Huber, Romed Kelmer, Thomas Klammer, Christian Plattner", { x: 0.6, y: 5.35, w: 11.5, h: 0.4, fontSize: 14, color: C.background1 });
    t(s, "Cloud Application Project WS 2026/27 · MCI Master DiBSE · Betreuer: Kristian Hasenjäger · 17.12.2026", { x: 0.6, y: 5.85, w: 11.5, h: 0.4, fontSize: 12, color: C.accent5 });
    s.addImage({ data: await icon("FaCloud", HEX.accent1), x: 9.6, y: 1.5, w: 3.0, h: 3.0, altText: "Wolke", objectName: "Wolke" });
  }

  // ================= 2 Ergebnis auf einen Blick =================
  {
    const open = req.filter((r) => !r.erreicht).map((r) => r.name.replace(/ \(\d+\)/, "")).join(", ");
    const s = slide("Inhalt", SEC[0], "Ergebnis auf einen Blick", N(1, "1:20",
      `Die Aufgabe nennt für Stufe 2: Container, IaC (8), Storage (4), Sicherheit (5) und Datenschutz (6), CI/CD (7), Observability (9), Performance (2), Kostenbewusstsein (11) und SRE-Grundlagen; Dokumentation (10) gilt weiter. ${nReq} von ${req.length} sind erreicht. „Erreicht“ heißt bei uns: jede zugehörige Prüfung bestanden. Teilweise (${open}) heißt: gebaut, aber ein Nachweis fehlt noch, zum Beispiel weil die erste nächtliche Prod-Sicherung oder die echte Abrechnung erst nach dem Go-live kommen. Dazu haben wir acht überprüfbare Zielwerte selbst festgelegt, bevor wir gemessen haben; ${nOk} von 8 sind erreicht, die Tabelle kommt in Teil 5. Der Stern auf den folgenden Folien markiert, was über die Anforderung hinausgeht.`));
    const cols = 4, gap = 0.25, w = (CW - (cols - 1) * gap) / cols, h = 1.32;
    for (let i = 0; i < V.anforderungen.length; i++) {
      const { erreicht: ok, name, wie } = V.anforderungen[i];
      const x = M + (i % cols) * (w + gap), y = 1.3 + Math.floor(i / cols) * (h + 0.18);
      card(s, x, y, w, h, C.background2, "Anforderung " + name);
      t(s, name, { x: x + 0.2, y: y + 0.13, w: w - 0.75, h: 0.4, fontSize: 15, bold: true, valign: "middle" });
      await iconCircle(s, ok ? "FaCheck" : "FaExclamation", x + w - 0.5, y + 0.15, 0.34, ok ? C.accent2 : C.accent3, "FFFFFF", (ok ? "erreicht" : "teilweise erreicht") + " " + name);
      t(s, wie, { x: x + 0.2, y: y + 0.58, w: w - 0.4, h: h - 0.66, fontSize: 13, color: C.text2 });
    }
    const fy = 5.95, fw = (CW - 2 * 0.3) / 3;
    const facts = [
      ["FaCheck", C.accent2, `${nReq} von ${req.length} Anforderungen erreicht, ${req.length - nReq} teilweise`],
      ["FaBullseye", C.accent4, `${nOk} von 8 selbst gesetzten Zielwerten erreicht`],
      ["FaStar", C.accent1, "über die Anforderung hinaus (auf den folgenden Folien)"],
    ];
    for (let i = 0; i < 3; i++) {
      const x = M + i * (fw + 0.3);
      await iconCircle(s, facts[i][0], x, fy + 0.04, 0.36, facts[i][1], "FFFFFF", "Fakt " + (i + 1));
      t(s, facts[i][2], { x: x + 0.5, y: fy, w: fw - 0.5, h: 0.46, valign: "middle", fontSize: 14 });
    }
  }

  // ================= 3 Architektur =================
  pres.addSection({ title: SEC[1] });
  {
    const s = slide("Inhalt", SEC[1], "Architektur", N(2, "1:00",
      "Unten das neue Netz team02-s2 mit eigener öffentlicher IP. Vier VMs mit klaren Rollen: ops ist Bastion, Pipeline-Runner und Monitoring; app-staging; app-prod mit Traefik vor bis zu 10 Spielcontainern und dem Autoscaler; db-prod mit Postgres auf einem eigenen Datenvolume, ohne öffentlichen Port. Oben GitHub: Actions bauen und prüfen das Image, GHCR speichert es, der Runner auf ops holt die Deploy-Jobs. Rechts der Object Storage für den Tofu-State und die Backups. Die Stufe-1-VM lief bis zum Go-live unverändert daneben; seit 12.12. abends ist sie als Snapshot und Template geparkt und in wenigen Minuten wiederherstellbar."));
    const png = fs.readFileSync(ARCH), pw = png.readUInt32BE(16), ph = png.readUInt32BE(20);
    const w = Math.min(CW, 5.4 * pw / ph), ih = w * ph / pw;
    s.addImage({ path: ARCH, x: (W - w) / 2, y: 1.35, w, h: ih, altText: "Architektur Stufe 2: GitHub (Actions, GHCR, Environments), CloudStack-Projekt mit Netz team02-s2 (ops, app-staging, app-prod, db-prod) und geparkter Stufe 1, Object Storage, ntfy und Lobby", objectName: "Architekturdiagramm" });
  }

  // ================= 4 Ressourcen, RAM und Kosten =================
  {
    const s = slide("Inhalt", SEC[1], "Ressourcen, RAM und Kosten (11)", N(2, "1:00",
      "Alles hier entsteht aus OpenTofu. Kostenbewusstsein heißt für uns: Größen messen statt schätzen. Rechts die Spitzen aus Prometheus während des Lasttests mit 40 Spielern und des Stresstests: app-prod nutzt höchstens etwa die Hälfte seines RAM, ein Spielcontainer höchstens 146 MiB. Darum reicht eine 4-GB-VM für 10 Spiele. Seit Stufe 2 läuft, haben wir die Stufe-1-VM geparkt: Snapshot und Template behalten, VM gelöscht. Das gibt 4 GB RAM für Stufe 3 frei und spart die Kosten der VM. Kosten: Stufe 1 laut Abrechnung 59 € im Monat; Stufe 2 aus denselben Einheitspreisen auf etwa 150 € geschätzt, mit laufender Stufe 1 wären es 209 €. Den echten Wert lesen wir aus der Abrechnung, sobald die Plattform die Tage ab 11.12. verbucht hat."));
    const rows = [
      ["Netz", "team02-s2, isolated, 10.1.2.0/24"],
      ["Public IP", "172.16.20.22 (Source NAT), Firewall nur aus dem VPN"],
      ["VMs", "ops 2c2g · app-prod 2c4g · db-prod 1c1g · app-staging 1c1g"],
      ["Volumes", "Daten 10 + 10 + 20 GB, DB-Volumes täglich als Snapshot"],
      ["Object Storage", "team02-tfstate (State), team02-backups (Object Lock)"],
      ["Stufe 1", "geparkt seit 12.12.: Snapshot + Template, Netz und IP bleiben"],
      ["Kosten (K-01)", V.kosten.zeile],
    ];
    const hdr = { bold: true, color: C.background1, fill: { color: C.text2 }, fontSize: 13 };
    const cell = { fontSize: 13, color: C.text1 };
    s.addTable([
      [{ text: "Ressource", options: hdr }, { text: "Stufe 2", options: hdr }],
      ...rows.map(([a, b]) => [{ text: a, options: { ...cell, bold: true } }, { text: nb(b), options: cell }]),
    ], { x: M, y: 1.35, w: 7.2, colW: [1.75, 5.45], rowH: 0.56, border: { type: "solid", pt: 0.75, color: "D5DDE3" }, valign: "middle", margin: [0.04, 0.12, 0.04, 0.12], objectName: "Ressourcen Tabelle" });
    t(s, "Belegt: " + V.ram.belegt, { x: M, y: 6.1, w: 7.2, h: 0.35, fontSize: 13, italic: true, color: C.accent4 });
    const labels = V.ram.vms.map((v) => v.name);
    s.addChart(pres.charts.BAR, [
      { name: "zugeteilt", labels, values: V.ram.vms.map((v) => v.zugeteilt_gb) },
      { name: "Spitze unter Last", labels, values: V.ram.vms.map((v) => v.genutzt_gb) },
    ], {
      x: 8.1, y: 1.25, w: 4.63, h: 4.1, barDir: "col", objectName: "RAM je VM",
      showTitle: true, title: "RAM je VM in GB", titleFontSize: 13, titleColor: HEX.dk1, titleFontFace: "+mn-lt",
      chartColors: [HEX.accent5, HEX.accent4], showValue: true, dataLabelPosition: "outEnd", dataLabelFontSize: 10, dataLabelColor: HEX.dk1, dataLabelFontFace: "+mn-lt", dataLabelFormatCode: "0.0",
      catAxisLabelColor: HEX.accent5, valAxisLabelColor: HEX.accent5, catAxisLabelFontSize: 10, valAxisLabelFontSize: 10, catAxisLabelFontFace: "+mn-lt", valAxisLabelFontFace: "+mn-lt",
      valAxisMinVal: 0, valAxisMaxVal: 4.5, valAxisMajorUnit: 1, valGridLine: { color: "D5DDE3", size: 0.5 }, catGridLine: { style: "none" },
      showLegend: true, legendPos: "b", legendFontSize: 11, legendColor: HEX.dk1, legendFontFace: "+mn-lt", barGapWidthPct: 50, barOverlapPct: -10,
    });
    t(s, V.ram.fussnote, { x: 8.1, y: 5.45, w: 4.63, h: 0.6, fontSize: 13, italic: true, color: C.accent4 });
  }

  // ================= 5 Infrastructure as Code =================
  pres.addSection({ title: SEC[2] });
  {
    const s = slide("Inhalt", SEC[2], "Infrastructure as Code (8)", N(3, "1:00",
      "In Stufe 1 haben wir alles per Web-UI und cmk angelegt. Jetzt entsteht alles aus OpenTofu und cloud-init, links der Ablauf jedes Applies. Zwei Schritte gehen über die Anforderung hinaus: plan_guard.sh bricht ab, sobald ein Plan etwas löschen will, das nicht freigegeben ist, und weil Stufe 1 im selben Projekt lief, haben wir sie vor und nach jedem Apply per API festgehalten; sie war jedes Mal identisch. Rechts: eine VM per Code-Änderung ersetzt, Daten erhalten, in 1:32 min. Die Cloud-VMs booten wir vorher lokal in QEMU mit denselben cloud-init-Daten. Beim ersten echten Apply trafen wir auf einen bekannten Fehler im CloudStack-Provider (upstream #355) und haben ihn mit getesteten cmk-Skripten umgangen, die Teil des Applies bleiben."));
    const steps = [
      ["tofu plan", "Netz, IP, Regeln, VMs, Volumes, Snapshot-Policies als Code", false],
      ["plan_guard.sh", "bricht ab bei Löschungen ohne ausdrückliche Freigabe", true],
      ["Stufe 1 festhalten", "Regeln, VM und IP von Stufe 1 per API vor dem Apply", true],
      ["tofu apply", "vom Laptop, State verschlüsselt in S3 mit Lock", false],
      ["Stufe 1 vergleichen", "nach jedem Apply identisch (I-05)", true],
      ["tofu plan", "„No changes“: Code und Cloud stimmen überein (I-02)", false],
    ];
    for (let i = 0; i < steps.length; i++) {
      const y = 1.35 + i * 0.78;
      s.addShape(pres.shapes.OVAL, { x: M, y: y + 0.04, w: 0.48, h: 0.48, fill: { color: C.accent1 }, line: { type: "none" }, objectName: "Schritt " + (i + 1) });
      t(s, String(i + 1), { x: M, y: y + 0.04, w: 0.48, h: 0.48, fontSize: 16, bold: true, color: C.background1, align: "center", valign: "middle" });
      t(s, steps[i][0], { x: M + 0.72, y, w: 4.0, h: 0.3, fontSize: 16, bold: true, fontFace: THEME.head });
      if (steps[i][2]) await star(s, M + 0.72 + steps[i][0].length * 0.125 + 0.12, y + 0.04, "Schritt " + (i + 1));
      t(s, steps[i][1], { x: M + 0.72, y: y + 0.31, w: 6.5, h: 0.3, color: C.text2 });
    }
    const x = 8.1, w = W - M - x;
    const right = [
      ["1:32 min", "VM per Code-Änderung ersetzt, Daten auf dem Volume erhalten (I-03)", false],
      ["QEMU-Boot-Test", "Cloud-VMs lokal mit denselben cloud-init-Daten gebootet (B-01…B-05)", true],
      ["upstream #355", "Provider-Fehler mit Projekt-VMs: getestete cmk-Skripte, weiter Teil von tofu apply", false],
    ];
    for (let i = 0; i < 3; i++) {
      const y = 1.35 + i * 1.6;
      card(s, x, y, w, 1.45, C.background2, "IaC Karte " + (i + 1));
      t(s, right[i][0], { x: x + 0.3, y: y + 0.12, w: w - 0.9, h: 0.5, fontSize: 24, bold: true, fontFace: THEME.head, valign: "middle" });
      if (right[i][2]) await star(s, x + w - 0.45, y + 0.25, "IaC Karte " + (i + 1));
      t(s, right[i][1], { x: x + 0.3, y: y + 0.68, w: w - 0.6, h: 0.7, color: C.text2 });
    }
    decision(s, "unveränderliche VMs per cloud-init, eigenes Netz neben Stufe 1. Preis: Änderung = neue VM; eine zusätzliche IP (3,11 €/Monat).");
    await starLegend(s);
  }

  // ================= 6 Container und Auslieferung =================
  {
    const s = slide("Inhalt", SEC[2], "Container und Auslieferung (7)", N(3, "1:00",
      "In Stufe 1 haben wir ein JAR gebaut und per scp kopiert. Jetzt geht jede Änderung denselben Weg: Pull Request mit Review und grünen Checks, das erzwingt GitHub. Build und Tests, Scans, Push nach GHCR; ab da wird nur noch der Digest weitergereicht, also bit-genau das geprüfte Image. Staging wird automatisch deployt und mit einem echten Spiel geprüft, Prod nur, wenn im Code „live“ steht. Beim Prod-Rollout wartet jede Instanz, bis ihr Spiel vorbei ist, danach prüft ein Host-Audit jeden Container. Der Rollback ist derselbe Weg mit dem vorherigen Digest, gemessen in Z5. Der Runner läuft auf unserer ops-VM, weil GitHubs Runner nicht ins VPN kommen; da er den Deploy-Schlüssel hat, verbietet ein eigener Test, dass dort je Code aus einem Pull Request läuft."));
    const steps = [
      ["FaCodeBranch", "Pull Request", "Review + grüne Checks erzwungen"],
      ["FaVial", "Build & Test", "Unit-, Image-, Stack-Tests"],
      ["FaSearch", "Scan", "Trivy, CodeQL, gitleaks"],
      ["FaBoxOpen", "Push", "GHCR, weiter nur per Digest"],
      ["FaFlask", "Staging", "Deploy + Prüfung mit echtem Spiel"],
      ["FaFlagCheckered", "Prod", "nur mit „live“, Drain, Host-Audit"],
    ];
    const gap = 0.3, w = (CW - 5 * gap) / 6, y = 1.35, h = 2.0;
    for (let i = 0; i < 6; i++) {
      const x = M + i * (w + gap), dark = i === 5;
      card(s, x, y, w, h, dark ? C.text2 : C.background2, "Pipeline " + (i + 1));
      await iconCircle(s, steps[i][0], x + (w - 0.5) / 2, y + 0.18, 0.5, C.accent1, "FFFFFF", "Pipeline " + (i + 1) + " Icon");
      t(s, steps[i][1], { x: x + 0.1, y: y + 0.78, w: w - 0.2, h: 0.35, fontSize: 15, bold: true, align: "center", color: dark ? C.background1 : C.text1 });
      t(s, steps[i][2], { x: x + 0.12, y: y + 1.15, w: w - 0.24, h: 0.8, align: "center", color: dark ? C.background1 : C.text2 });
      if (i < 5) await chevron(s, x + w + 0.07, y + h / 2 - 0.08, i + 1);
    }
    const cw = (CW - 2 * 0.3) / 3, cy = 3.6, ch = 2.3;
    const cards = [
      ["FaDocker", "Image", "Multi-Stage, Java 25, nicht root, read-only, Basis-Images per Digest gepinnt; Kaltstart 6,66 s (F-03)", false],
      ["FaUndoAlt", "Rollback", "„Run workflow“ mit dem vorherigen Digest, ohne Drain; gemessen in Z5 (D-01)", false],
      ["FaUserLock", "Runner-Schutz", "Test verbietet Jobs auf unserem Runner für Pull Requests, mit Negativ-Fixtures", true],
    ];
    for (let i = 0; i < 3; i++) {
      const x = M + i * (cw + 0.3);
      card(s, x, cy, cw, ch, C.background2, "Container Karte " + (i + 1));
      await iconCircle(s, cards[i][0], x + 0.3, cy + 0.28, 0.5, C.accent4, "FFFFFF", "Container Karte " + (i + 1) + " Icon");
      t(s, cards[i][1], { x: x + 0.95, y: cy + 0.25, w: cw - 1.5, h: 0.56, fontSize: 20, bold: true, fontFace: THEME.head, valign: "middle" });
      if (cards[i][3]) await star(s, x + cw - 0.45, cy + 0.42, "Container Karte " + (i + 1));
      t(s, cards[i][2], { x: x + 0.3, y: cy + 1.0, w: cw - 0.6, h: 1.2, color: C.text2 });
    }
    decision(s, "Freigabe = geprüfter, gemergter PR + „live“ im Code. Preis: kein manueller Halt zwischen Staging und Prod.");
    await starLegend(s);
  }

  // ================= 7 Sicherheit und Datenschutz =================
  {
    const s = slide("Inhalt", SEC[2], "Sicherheit (5) und Datenschutz (6)", N(4, "1:00",
      "Netz und Login wie in Stufe 1: nur aus dem VPN, SSH nur per Key. Neu ist, was dazukam. Beim Wettbewerb werden andere Gruppen unseren Server angreifen, deshalb begrenzt Traefik die Verbindungen je Quell-IP, ohne Änderung am gemeinsamen Protokoll; das Ergebnis steht in Z7. Die Datenbank hat keinen öffentlichen Port. In der Pipeline findet Trivy 0 kritische Lücken; die drei hohen liegen in glibc des Basis-Images und sind mit dem nächsten Neubau behoben. Keine Secrets in Git-Historie oder Tofu-State. Datenschutz rechts: Spielernamen wurden in Stufe 1 nur geschrieben, nie gelesen, also speichern wir sie gar nicht mehr. Nachweis auf Prod: ein Spiel mit „Alice“ und „Bob“, danach 0 Treffer in den Logs."));
    const rows = [
      ["FaNetworkWired", "Netz", "nur aus dem VPN; offen nur 22, 3000, 9082–9091, 9182; Regeln per API geprüft (S-13, S-20)", false],
      ["FaUserShield", "Andere Gruppen", "Limits je Quell-IP und Container, fehlerhafte Nachrichten getestet (Z7, S-12)", true],
      ["FaDatabase", "Datenbank", "eigene VM ohne öffentlichen Port, nur app-prod erreicht Postgres (S-16)", false],
      ["FaKey", "Lieferkette und Secrets", "0 CRITICAL im Image (S-15); keine Secrets in Historie und State (S-21)", false],
    ];
    const x = M, w = 7.05, h = 1.08;
    for (let i = 0; i < 4; i++) {
      const y = 1.35 + i * (h + 0.18);
      card(s, x, y, w, h, C.background2, "Schicht " + (i + 1));
      await iconCircle(s, rows[i][0], x + 0.25, y + (h - 0.56) / 2, 0.56, C.accent4, "FFFFFF", "Schicht " + (i + 1) + " Icon");
      t(s, rows[i][1], { x: x + 1.05, y: y + 0.12, w: 4, h: 0.33, fontSize: 16, bold: true });
      if (rows[i][3]) await star(s, x + 1.05 + rows[i][1].length * 0.11 + 0.15, y + 0.17, "Schicht " + (i + 1));
      t(s, rows[i][2], { x: x + 1.05, y: y + 0.46, w: w - 1.25, h: 0.58, color: C.text2 });
    }
    const dx = 8.0, dw = W - M - dx;
    card(s, dx, 1.35, dw, 4.95, C.text2, "Datenschutz Karte");
    await iconCircle(s, "FaEye", dx + 0.3, 1.6, 0.55, C.accent1, "FFFFFF", "Datenschutz");
    t(s, "Datenschutz (6)", { x: dx + 1.0, y: 1.6, w: dw - 1.6, h: 0.55, fontSize: 18, bold: true, color: C.background1, valign: "middle" });
    await star(s, dx + dw - 0.5, 1.77, "Datenschutz");
    t(s, [
      { text: "Spielernamen gar nicht mehr gespeichert (Migration V3)", options: { bullet: true, breakLine: true } },
      { text: "Laufendes Spiel: Snapshot nur bis Spielende, Reste nach 24 h gelöscht", options: { bullet: true, breakLine: true } },
      { text: "Ergebnisse ohne Namen, nach 90 Tagen gelöscht", options: { bullet: true, breakLine: true } },
      { text: "Logs: Namen und VPN-Adressen maskiert; 0 Treffer nach einem Prod-Spiel (G-01)", options: { bullet: true, breakLine: true } },
      { text: "Backups ohne Snapshot-Zeilen; Verzeichnis in DATENSCHUTZ.md", options: { bullet: true } },
    ], { x: dx + 0.3, y: 2.4, w: dw - 0.6, h: 3.7, color: C.background1, paraSpaceAfter: 8 });
    await starLegend(s);
  }

  // ================= 8 Storage und Wiederherstellung =================
  {
    const s = slide("Inhalt", SEC[2], "Storage und Wiederherstellung (4)", N(4, "1:00",
      "In Stufe 1 lag der Spielstand nur im Arbeitsspeicher; ein Absturz hat das Spiel beendet. Jetzt Postgres auf einer eigenen VM mit eigenem Datenvolume. Oben die Sicherungskette: jede Nacht ein Dump, mit age verschlüsselt, der private Schlüssel liegt nie auf einer VM. Abgelegt mit Object Lock im Modus Compliance: 14 Tage kann niemand die Sicherung löschen, auch wir nicht; ausprobiert, AccessDenied. Der Restore vom Laptop ist Z4. Unten, was beim Absturz eines Spielservers mitten im Spiel passiert: Docker startet den Container neu, er ist nach etwa 7 s wieder erreichbar (Z2), die Clients verbinden sich automatisch, und dasselbe Spiel läuft bis zum Ende weiter. Die Zeit bis zum Wiederverbinden stammt aus dem lokalen Test (F-01), die Erreichbarkeit aus der Cloud (F-11)."));
    const chain = [
      ["Postgres", "eigene DB-VM, Volume fail-closed", false],
      ["Nächtlicher Dump", "ohne Snapshot-Zeilen mit Namen", false],
      ["age-verschlüsselt", "privater Schlüssel nie auf einer VM", false],
      ["Object Lock", "Compliance: 14 Tage unlöschbar", true],
      ["Restore", "vom Laptop, Prüfsummen gleich (Z4)", false],
    ];
    const gap = 0.3, w = (CW - 4 * gap) / 5, y = 1.35, h = 1.3;
    for (let i = 0; i < 5; i++) {
      const x = M + i * (w + gap), dark = i === 3;
      card(s, x, y, w, h, dark ? C.text2 : C.background2, "Sicherungskette " + (i + 1));
      t(s, chain[i][0], { x: x + 0.2, y: y + 0.15, w: w - (chain[i][2] ? 0.6 : 0.3), h: 0.4, fontSize: 16, bold: true, color: dark ? C.background1 : C.text1 });
      if (chain[i][2]) await star(s, x + w - 0.37, y + 0.2, "Sicherungskette " + (i + 1));
      t(s, chain[i][1], { x: x + 0.2, y: y + 0.58, w: w - 0.4, h: 0.65, color: dark ? C.background1 : C.text2 });
      if (i < 4) await chevron(s, x + w + 0.07, y + h / 2 - 0.08, i + 1);
    }
    await iconCircle(s, "FaLock", M, 2.87, 0.4, C.accent6, "FFFFFF", "Löschversuch");
    t(s, [
      { text: "Löschversuch mit unserem eigenen Schlüssel, auch mit Bypass: ", options: {} },
      { text: "AccessDenied (S-18)", options: { bold: true } },
    ], { x: M + 0.55, y: 2.82, w: CW - 0.6, h: 0.5, fontSize: 15, valign: "middle" });

    t(s, "Absturz mitten im Spiel: dasselbe Spiel läuft weiter", { x: M, y: 3.6, w: 7, h: 0.4, fontSize: 16, bold: true });
    await star(s, M + 5.35, 3.69, "Absturz");
    const lx0 = M + 0.2, lx1 = W - M - 0.2, ly = 4.95, maxT = 12;
    s.addShape(pres.shapes.LINE, { x: lx0, y: ly, w: lx1 - lx0, h: 0, line: { color: C.accent5, width: 1.25 }, objectName: "Zeitachse" });
    const pts = [
      [0, "0 s", "JVM-Absturz (kill -SEGV)", "up", C.accent4],
      [7.0, "+7,0 s", "wieder erreichbar (Z2, Cloud)", "up", C.accent4],
      [7.8, "~+7,8 s", "beide Clients zurück im selben Spiel (F-01, lokal)", "down", C.accent2],
      [12, "Ende", "dasselbe Spiel endet regulär", "up", C.accent2],
    ];
    for (const [tt, lbl, desc, pos, col] of pts) {
      const cx = lx0 + (lx1 - lx0) * tt / maxT;
      s.addShape(pres.shapes.OVAL, { x: cx - 0.11, y: ly - 0.11, w: 0.22, h: 0.22, fill: { color: col }, line: { color: C.background1, width: 1.5 }, objectName: "Punkt " + lbl });
      const bw = 2.8, bx = Math.min(Math.max(cx - bw / 2, M), W - M - bw);
      const al = cx - bw / 2 < M ? "left" : cx + bw / 2 > W - M ? "right" : "center";
      const y0 = pos === "up" ? ly - 0.78 : ly + 0.2;
      t(s, lbl, { x: bx, y: y0, w: bw, h: 0.28, fontSize: 12, bold: true, color: C.accent4, align: al });
      t(s, desc, { x: bx, y: y0 + 0.28, w: bw, h: 0.3, fontSize: 13, align: al });
    }
    decision(s, "eigene DB-VM, damit die App-VMs zustandslos sind (Vorbereitung Stufe 3); Compliance statt Governance, weil Governance unser eigener Schlüssel umgehen könnte.", 5.95);
    await starLegend(s);
  }

  // ================= 9 Observability und SRE =================
  {
    const s = slide("Inhalt", SEC[2], "Observability (9) und SRE-Grundlagen", N(5, "1:00",
      "In Stufe 1 wurde ein hängender Prozess nicht erkannt. Jetzt: Prometheus und Loki auf der ops-VM, Alertmanager, ntfy, Push aufs Handy; wie schnell, steht in Z6. Die Probe macht einen echten WebSocket-Handshake auf das Spiel, ein einfacher TCP-Check wäre auch bei totem Spiel grün. SRE-Grundlagen: SLOs mit Error Budget, Burn-Rate-Alarme über zwei Zeitfenster und für jeden Alarm ein Abschnitt im Runbook. Die Alarme haben bei unseren eigenen Last- und Neustart-Tests auf Prod angeschlagen, wie vorgesehen. Den Verfügbarkeitswert selbst haben wir geprüft: 302 s Ausfall auf Staging, erwartet 0,748, gemessen 0,75. Und unser eigenes Monitoring hatte eine Lücke: cAdvisor sah in der Cloud keine Container; dazu gibt es ein Postmortem ohne Schuldzuweisung mit sechs Maßnahmen."));
    const flow = [["FaChartLine", "Prometheus, Loki"], ["FaBell", "Alertmanager"], ["FaPaperPlane", "ntfy.sh"], ["FaMobileAlt", "Handy (Z6)"]];
    const fx = M, fw = 5.9, step = fw / 4;
    for (let i = 0; i < 4; i++) {
      const cx = fx + i * step + step / 2;
      await iconCircle(s, flow[i][0], cx - 0.35, 1.4, 0.7, i === 3 ? C.accent1 : C.accent4, "FFFFFF", "Alarmweg " + (i + 1));
      t(s, flow[i][1], { x: cx - step / 2, y: 2.2, w: step, h: 0.35, align: "center", color: C.text2 });
      if (i < 3) await chevron(s, cx + step / 2 - 0.08, 1.67, i + 1);
    }
    card(s, fx, 2.85, fw, 1.75, C.text2, "SLI Karte");
    t(s, "0,75 statt 0,748", { x: fx + 0.3, y: 3.0, w: fw - 0.9, h: 0.65, fontSize: 30, bold: true, color: C.background1, fontFace: THEME.head, valign: "middle" });
    await star(s, fx + fw - 0.45, 3.2, "SLI");
    t(s, "Negativkontrolle: 302 s Ausfall auf Staging, der Verfügbarkeitswert sinkt genau so weit (A-01)", { x: fx + 0.3, y: 3.7, w: fw - 0.6, h: 0.8, color: C.background1 });
    card(s, fx, 4.8, fw, 1.25, C.background2, "Runbook Karte");
    await iconCircle(s, "FaBook", fx + 0.25, 4.95, 0.5, C.accent1, "FFFFFF", "Runbook");
    t(s, "Runbook je Alarm", { x: fx + 0.9, y: 4.92, w: fw - 1.1, h: 0.4, fontSize: 16, bold: true, valign: "middle" });
    t(s, "Ursache, erste Schritte und Befehle für jeden Alarm in RUNBOOK.md", { x: fx + 0.9, y: 5.35, w: fw - 1.1, h: 0.6, color: C.text2 });
    const rx = 6.85, rw = W - M - rx;
    const cards = [
      ["FaPlug", "Probe prüft das Spiel", "WebSocket-Handshake auf /game statt TCP: ein toter Server hinter laufendem Traefik fällt auf", true],
      ["FaBullseye", "SLOs und Error Budget", "Burn-Rate-Alarme über zwei Zeitfenster; schlugen bei unseren eigenen Tests auf Prod an", false],
      ["FaClipboardList", "Postmortem (PM-01)", "cAdvisor sah in der Cloud keine Container → nachgestellt, behoben, neuer Alarm", false],
    ];
    for (let i = 0; i < 3; i++) {
      const y = 1.35 + i * 1.6, x = rx;
      card(s, x, y, rw, 1.45, C.background2, "SRE Karte " + (i + 1));
      await iconCircle(s, cards[i][0], x + 0.25, y + 0.22, 0.5, C.accent1, "FFFFFF", "SRE Karte " + (i + 1) + " Icon");
      t(s, cards[i][1], { x: x + 0.9, y: y + 0.2, w: rw - 1.5, h: 0.55, fontSize: 16, bold: true, valign: "middle" });
      if (cards[i][3]) await star(s, x + rw - 0.45, y + 0.36, "SRE Karte " + (i + 1));
      t(s, cards[i][2], { x: x + 0.25, y: y + 0.8, w: rw - 0.5, h: 0.6, color: C.text2 });
    }
    await starLegend(s);
  }

  // ================= 10 Verifikation der Zielwerte =================
  pres.addSection({ title: SEC[3] });
  {
    const z8 = zw.Z8;
    const s = slide("Inhalt", SEC[3], "Verifikation der Zielwerte", N(5, "1:00",
      `Die Zielwerte aus allen Teilen an einer Stelle. Wie in Stufe 1 hat jeder einen konkreten Test. Was über Stufe 1 hinausgeht: das Bestehenskriterium stand in evidence/INDEX.md, bevor der Test zum ersten Mal lief, und wo möglich gibt es eine Negativkontrolle, also einen absichtlichen Fehler, den der Test erkennen muss. Fehlgeschlagene Läufe bleiben in den Nachweisen stehen. ${nOk} von 8 erreicht. Z8 ${z8.erreicht ? "ist erreicht" : "nicht"}: ${V.zielwerte_fussnote} Wir berichten den gemessenen Wert, weil man ein Kriterium nicht nachträglich ändert. Grenzen offen nennen: Z1 von einem Laptop statt zwei, Z3 ein Lauf statt drei. [Stand ${V.stand}]`));
    const hdr = { bold: true, color: C.background1, fill: { color: C.text2 }, fontSize: 13 };
    const cell = { fontSize: 13, color: C.text1 };
    s.addTable([
      ["Nr.", "Zielwert", "Test", "Ergebnis"].map((h) => ({ text: h, options: hdr })),
      ...V.zielwerte.map((z) => [
        { text: z.nr, options: { ...cell, bold: true } },
        { text: nb(z.ziel), options: cell },
        { text: nb(z.test), options: cell },
        { text: nb(z.ergebnis), options: { ...cell, bold: true, color: z.erreicht ? C.accent2 : C.accent6 } },
      ]),
    ], { x: M, y: 1.3, w: CW, colW: [0.65, 5.0, 3.85, 2.63], rowH: 0.5, border: { type: "solid", pt: 0.75, color: "D5DDE3" }, valign: "middle", margin: [0.04, 0.12, 0.04, 0.12], objectName: "Zielwerte Tabelle" });
    t(s, V.zielwerte_fussnote, { x: M, y: 5.95, w: CW, h: 0.32, fontSize: 12, italic: true, color: C.accent4 });
    await star(s, M, 6.4, "Prüfmethode");
    t(s, "Kriterium vor dem ersten Lauf festgelegt, wo möglich mit Negativkontrolle; 88 Nachweisdateien, Fehlschläge bleiben stehen", { x: M + 0.32, y: 6.35, w: CW - 0.4, h: 0.32, fontSize: 12, color: C.text2, valign: "middle" });
  }

  // ================= 11 Demo (ausgeblendet wie in Stufe 1) =================
  {
    const s = slide("Inhalt", SEC[3], "Demo: Absturz mitten im Spiel", N(5, "1:30",
      "OPTIONAL, wie in Stufe 1 ausgeblendet; einblenden, wenn VPN und Zeit es erlauben. Nur Staging, nie Prod. Vorher: VPN an, Env-Datei geladen, demo/two_clients.sh --check grün. Zwei Clients auf „Team02 Staging #1“, Spiel starten, dann im Terminal kill -SEGV 1 im Container game-1 (Befehle in demo/DEMO.md). Die Clients verbinden sich nach etwa 7 s neu, das Spiel geht weiter. Optional Hänger für den Handy-Alarm (dauert ca. 1,5 min) und danach UNBEDINGT zurücksetzen: SIGCONT und Autoscaler-Timer starten. Rückfallebene: Clip bzw. Screenshot links."));
    s.hidden = !process.env.SHOW_ALL;
    s.addShape(pres.shapes.ROUNDED_RECTANGLE, { x: M, y: 1.4, w: 7.4, h: 4.9, rectRadius: 0.08, fill: { color: C.text1 }, line: { color: C.accent5, width: 1.5, dashType: "dash" }, objectName: "Platz für Screenshot" });
    await iconCircle(s, "FaFilm", M + 3.7 - 0.4, 3.0, 0.8, C.accent4, "FFFFFF", "Clip");
    t(s, "Screenshot oder Clip einfügen: zwei Clients im selben Spiel nach dem Absturz", { x: M + 0.6, y: 4.0, w: 6.2, h: 0.8, color: C.accent5, align: "center" });
    const dx = 8.3, dw = W - M - dx;
    card(s, dx, 1.4, dw, 4.9, C.background2, "Ablauf Karte");
    await iconCircle(s, "FaPlay", dx + 0.3, 1.65, 0.5, C.accent1, "FFFFFF", "Ablauf");
    t(s, "Ablauf", { x: dx + 0.95, y: 1.65, w: dw - 1.2, h: 0.5, fontSize: 18, bold: true, valign: "middle" });
    t(s, [
      { text: "Zwei Clients auf „Team02 Staging #1“, Spiel läuft", options: { bullet: { type: "number" }, breakLine: true } },
      { text: "Spielserver abstürzen lassen: kill -SEGV 1", options: { bullet: { type: "number" }, breakLine: true } },
      { text: "Clients verbinden neu, dasselbe Spiel geht weiter (~7 s)", options: { bullet: { type: "number" }, breakLine: true } },
      { text: "Optional: Hänger → Alarm am Handy (~1,5 min)", options: { bullet: { type: "number" } } },
    ], { x: dx + 0.3, y: 2.45, w: dw - 0.6, h: 3.6, paraSpaceAfter: 10 });
  }

  // ================= 12 Offene Punkte und Risiken =================
  pres.addSection({ title: SEC[4] });
  {
    const s = slide("Inhalt", SEC[4], "Offene Punkte und Risiken", N(6, "1:00",
      `Zuerst die Punkte, die wir in Stufe 1 angekündigt hatten. Spielstand und hängende Prozesse sind gelöst. TLS für die Spielverbindung haben wir zurückgestellt: dafür braucht es einen DNS-Namen, den wir nicht beantragt haben; es bleibt für Stufe 3. Dann die aktuellen Punkte: die Verfügbarkeit unter Ziel, verursacht durch unsere eigenen Tests. Die Plattform läuft auf einem Server, echte Hochverfügbarkeit ist deshalb nicht möglich. Gegen Lobby-Squatting und Nachrichtenfluten in einer offenen Verbindung hilft ohne Änderung am Spiel-Code nur das CPU-Limit; das akzeptieren wir bewusst. Und einige Nachweise sind noch offen. [Stand ${V.stand}]`));
    t(s, "Punkt", { x: M + 0.75, y: 1.25, w: 4, h: 0.3, fontSize: 12, color: C.accent5 });
    t(s, "Stand bzw. Maßnahme", { x: 6.45, y: 1.25, w: 4, h: 0.3, fontSize: 12, color: C.accent5 });
    const rh = 0.62, n = V.offen.length, gap = Math.min(0.1, (5.2 - n * rh) / Math.max(1, n - 1));
    for (let i = 0; i < n; i++) {
      const { geloest, punkt, massnahme } = V.offen[i];
      const y = 1.6 + i * (rh + gap);
      card(s, M, y, CW, rh, C.background2, "Punkt " + (i + 1));
      await iconCircle(s, geloest ? "FaCheck" : "FaExclamation", M + 0.2, y + (rh - 0.36) / 2, 0.36, geloest ? C.accent2 : C.accent3, "FFFFFF", geloest ? "gelöst" : "offen");
      t(s, punkt, { x: M + 0.75, y, w: 5.0, h: rh, bold: true, valign: "middle" });
      t(s, "→  " + massnahme, { x: 6.45, y, w: W - M - 6.45 - 0.2, h: rh, valign: "middle", color: C.text2 });
    }
  }

  // ================= 13 Erkenntnisse und nächste Schritte =================
  {
    const s = slide("Inhalt dunkel", SEC[4], "Erkenntnisse und nächste Schritte", N(6, "0:45",
      "Reflexion. Erstens: alles war lokal getestet, trotzdem scheiterte der erste echte Apply an drei Stellen, die nur in der Cloud sichtbar waren; den ersten Durchstich hätten wir früher machen sollen. Zweitens: eine Messung ist erst glaubwürdig, wenn eine Negativkontrolle zeigt, dass sie einen Fehler auch sieht. Drittens: Tests auf Prod kosten Error Budget, das muss man vorher einplanen. Stufe 3 am 04.02.: Spiele auf einer anderen Instanz fortsetzen, mehrere App-VMs mit Load Balancing und Autoscaling. Die Grundlage steht: zustandslose App-VMs, eine eigene DB-VM, und durch das Parken von Stufe 1 sind 4 GB RAM frei."));
    const w = (CW - 0.4) / 2, y = 1.4, h = 3.6;
    const boxes = [
      ["FaLightbulb", "Was wir gelernt haben", [
        "Lokale Tests ersetzen den frühen Durchstich in die Cloud nicht: drei Fehler zeigten sich erst dort",
        "Eine Messung braucht eine Negativkontrolle: so fanden wir einen Fehler im eigenen SLI",
        "Tests auf Prod kosten Error Budget: vorher einplanen",
        "Kriterien vorher festlegen, Ergebnisse nachher nicht umdeuten",
      ]],
      ["FaRocket", "Stufe 3 (04.02.)", [
        "Spiel auf einer anderen Instanz fortsetzen (Suche nach Spiel statt nach Instanz)",
        "Mehrere App-VMs mit Load Balancing und Autoscaling, 4 GB RAM dafür frei",
        "TLS für die Spielverbindung",
        "Game Day: Angriffe wie beim Wettbewerb",
      ]],
    ];
    for (let i = 0; i < 2; i++) {
      const x = M + i * (w + 0.4);
      s.addShape(pres.shapes.ROUNDED_RECTANGLE, { x, y, w, h, rectRadius: 0.08, fill: { color: "2E3E4E" }, line: { color: "4A5B6C", width: 0.75 }, objectName: boxes[i][1] });
      await iconCircle(s, boxes[i][0], x + 0.3, y + 0.3, 0.55, C.accent1, "FFFFFF", boxes[i][1] + " Icon");
      t(s, boxes[i][1], { x: x + 1.0, y: y + 0.3, w: w - 1.3, h: 0.55, fontSize: 18, bold: true, color: C.background1, valign: "middle" });
      t(s, boxes[i][2].map((b, k, a) => ({ text: b, options: { bullet: true, breakLine: k < a.length - 1 } })),
        { x: x + 0.3, y: y + 1.15, w: w - 0.6, h: h - 1.4, color: C.background1, paraSpaceAfter: 8 });
    }
  }

  // ================= 14 Danke =================
  {
    const s = slide("Titel", SEC[4], null, N(6, "Rest",
      "Restzeit für Fragen. Mögliche Rückfragen: Warum kein TLS? (DNS-Name nötig, bewusst auf Stufe 3 verschoben.) Warum Compose statt Kubernetes? (Die Plattform bietet keinen Kubernetes-Dienst; ein Host je Rolle reicht für Stufe 2.) Warum keine Pflicht-Reviewer für Prod? (Freigabe ist der geprüfte, gemergte PR plus „live“ im Code; nachvollziehbar und testbar.) Warum liegt die Verfügbarkeit unter Ziel? (eigene Tests auf Prod; Messwert berichtet, Messfehler behoben.) Wie kommt Stufe 1 zurück? (VM aus dem Template team02-game-01-park-20261212, RUNBOOK.) Wo sind die Nachweise? (cloud-project/stufe2/evidence, jede ID auf den Folien.)"));
    t(s, "Danke! Fragen?", { x: 0.6, y: 2.9, w: 8.5, h: 1.0, fontSize: 44, bold: true, color: C.background1, fontFace: THEME.head, valign: "middle" });
    t(s, "Bericht, Runbook und Nachweise: Branch cloud-project", { x: 0.6, y: 3.95, w: 8.5, h: 0.5, fontSize: 18, color: C.accent1 });
    s.addImage({ data: await icon("FaCloud", HEX.accent1), x: 9.6, y: 2.2, w: 3.0, h: 3.0, altText: "Wolke", objectName: "Wolke" });
  }

  await pres.writeFile({ fileName: OUT });
  await applyTheme(OUT);
  console.log("wrote", OUT);
})().catch((e) => { console.error(e); process.exit(1); });
