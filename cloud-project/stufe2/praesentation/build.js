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
function slide(master, sectionTitle, title, notes, hidden) {
  const s = pres.addSlide({ masterName: master, sectionTitle });
  if (title) s.addText(title, { placeholder: "title" });
  if (notes) {
    const m = notes.match(/^Sprecher (\d)\n/);
    if (HAND[title]) notes += "\n\n" + HAND[title];
    const words = notes.split(/\s+/).length;
    const min = words / 130;
    if (m && !hidden) SPEAK[m[1]] = (SPEAK[m[1]] || 0) + min;
    const mm = Math.floor(min), ss = Math.round((min - mm) * 60);
    notes = notes.replace(/^Sprecher (\d)\n/, `Sprecher $1 · ca. ${mm}:${String(ss).padStart(2, "0")} min\n`);
    s.addNotes(notes);
    // visible speaker tag, so the split is clear on the slide itself
    if (m) s.addText("Sprecher " + m[1], { x: W - M - 1.5, y: 0.1, w: 1.5, h: 0.28, fontSize: 11, bold: true, align: "right", margin: 0, color: master === "Inhalt" ? HEX.accent4 : HEX.accent1 });
  }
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
// Notes header: speaker and speaking time (130 words/min); per-speaker totals are printed after the build
const SPEAK = {};
const HAND = {
  "Architektur": "Übergabe an Sprecher 2: „Wie das alles aus Code entsteht und was es kostet, zeigt [Name].“",
  "Infrastructure as Code (8)": "Übergabe an Sprecher 3: „Wie neuer Code sicher in Produktion kommt und wie wir ihn absichern, zeigt [Name].“",
  "Storage und Wiederherstellung (4)": "Übergabe an Sprecher 4: „Was passiert, wenn trotzdem etwas ausfällt, und wie wir es sehen: [Name].“",
  "Grafana: SLO und Error Budget": "Übergabe an Sprecher 5: „Ob wir unsere Ziele wirklich erreicht haben und was wir gelernt haben: [Name].“",
};

// Screenshot slot: uses screenshots/<file> when it exists, otherwise a dashed placeholder that says what to capture
const SHOTS = path.join(HERE, "screenshots");
function shot(s, file, x, y, w, h, hint) {
  const f = path.join(SHOTS, file);
  if (fs.existsSync(f)) {
    const png = fs.readFileSync(f);
    const pw = png.readUInt32BE(16), ph = png.readUInt32BE(20);
    const k = Math.min(w / pw, h / ph), iw = pw * k, ih = ph * k;
    s.addShape(pres.shapes.RECTANGLE, { x: x + (w - iw) / 2 - 0.03, y: y + (h - ih) / 2 - 0.03, w: iw + 0.06, h: ih + 0.06, fill: { color: "D5DDE3" }, line: { type: "none" }, objectName: "Rahmen " + file });
    s.addImage({ path: f, x: x + (w - iw) / 2, y: y + (h - ih) / 2, w: iw, h: ih, altText: hint, objectName: "Screenshot " + file });
    return true;
  }
  s.addShape(pres.shapes.ROUNDED_RECTANGLE, { x, y, w, h, rectRadius: 0.08, fill: { color: C.text1 }, line: { color: C.accent5, width: 1.5, dashType: "dash" }, objectName: "Platz " + file });
  t(s, "Screenshot fehlt: screenshots/" + file + "\n" + hint, { x: x + 0.5, y: y + h / 2 - 0.6, w: w - 1.0, h: 1.2, color: C.accent1, align: "center", valign: "middle", fontSize: 16 });
  MISSING.push(file);
  return false;
}
const MISSING = [];
const N = (sp, _zeit, text) => `Sprecher ${sp}\n${text}`;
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


// Cost estimate, derived from the November statement (K-01); nothing typed twice
const r2 = (x) => Math.round(x * 100) / 100;
const eur = (x) => x.toFixed(2).replace(".", ",");
const COST = (() => {
  // the statement's 4-decimal values rounded to cents first, as in K-01
  const n = { vm: r2(V.kosten.nov.vm), ip: r2(V.kosten.nov.ip), volume: r2(V.kosten.nov.volume), volume_gb: V.kosten.nov.volume_gb, vm_ram_gb: V.kosten.nov.vm_ram_gb };
  const perGB = n.vm / n.vm_ram_gb, vol = n.volume / n.volume_gb;
  const vm = { prod: n.vm, ops: r2(perGB * 2), stg: r2(perGB), db: r2(perGB) };
  const s2 = { vm: r2(vm.prod + vm.ops + vm.stg + vm.db), vol: r2(vol * V.kosten.stufe2.volumes_gb), ip: n.ip };
  const s1 = r2(n.vm + n.ip + n.volume);
  return { n, perGB, vol, vm, s2, s1, total: r2(s2.vm + s2.vol + s2.ip), both: r2(s2.vm + s2.vol + s2.ip + s1) };
})();

(async () => {
  // ================= 1 Titel =================
  pres.addSection({ title: SEC[0] });
  {
    const s = slide("Titel", SEC[0], null, N(1, "0:20",
      "Begrüßung. Stufe 1 hat den Spieleserver auf eine per Hand eingerichtete VM gebracht. In Stufe 2 haben wir daraus ein System gemacht, das aus Code entsteht, über eine Pipeline ausgeliefert wird, seine Daten sichert und sich selbst überwacht. Wir gehen die Anforderungen der Reihe nach durch: jeweils was wir gebaut haben, warum, und wie wir es geprüft haben. Wir sprechen zu fünft, jede:r einen Teil; die Übergaben stehen jeweils am Ende der Notizen."));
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
      `Die Aufgabe nennt für Stufe 2: Container, IaC (8), Storage (4), Sicherheit (5) und Datenschutz (6), CI/CD (7), Observability (9), Performance (2), Kostenbewusstsein (11) und SRE-Grundlagen; Dokumentation (10) gilt weiter. ${nReq} von ${req.length} sind erreicht. „Erreicht“ heißt bei uns: jede zugehörige Prüfung bestanden. Teilweise (${open}) heißt: gebaut, aber ein Nachweis fehlt noch, zum Beispiel weil die erste nächtliche Prod-Sicherung oder die echte Abrechnung erst nach dem Go-live kommen. Dazu haben wir acht überprüfbare Zielwerte selbst festgelegt, bevor wir gemessen haben; ${nOk} von 8 sind erreicht, die Tabelle zeigt Sprecher 5. Der Stern auf den folgenden Folien markiert, was über die Anforderung hinausgeht.`));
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
    const s = slide("Inhalt", SEC[1], "Architektur", N(1, "1:00",
      "Unten das neue Netz team02-s2 mit eigener öffentlicher IP. Vier VMs mit klaren Rollen: ops ist Bastion, Pipeline-Runner und Monitoring; app-staging; app-prod mit Traefik vor bis zu 10 Spielcontainern und dem Autoscaler; db-prod mit Postgres auf einem eigenen Datenvolume, ohne öffentlichen Port. Oben GitHub: Actions bauen und prüfen das Image, GHCR speichert es, der Runner auf ops holt die Deploy-Jobs. Rechts der Object Storage für den Tofu-State und die Backups. Die Stufe-1-VM lief bis zum Go-live unverändert daneben; seit 12.12. abends ist sie als Snapshot und Template geparkt und in wenigen Minuten wiederherstellbar."));
    // Native shapes in three bands: access and delivery (top), the CloudStack project (below)
    const frame = (x, y, w, h, title, o = {}) => {
      s.addShape(pres.shapes.ROUNDED_RECTANGLE, { x, y, w, h, rectRadius: 0.08, fill: { color: o.fill || C.background1 }, line: { color: o.line || HEX.accent5, width: 1.25, dashType: o.dash ? "dash" : "solid" }, objectName: "Rahmen " + title });
      t(s, title, { x: x + 0.12, y: y + 0.05, w: w - 0.24, h: 0.26, fontSize: 11, bold: true, color: o.titleColor || HEX.accent4, valign: "middle", align: o.right ? "right" : "left" });
    };
    const box = (x, y, w, h, name, lines, o = {}) => {
      s.addShape(pres.shapes.ROUNDED_RECTANGLE, { x, y, w, h, rectRadius: 0.06, fill: { color: o.fill || C.background1 }, line: { color: o.line || HEX.accent4, width: 1, dashType: o.dash ? "dash" : "solid" }, objectName: name });
      t(s, name, { x: x + 0.1, y: y + 0.07, w: w - 0.2, h: 0.28, fontSize: o.big ? 14 : 12, bold: true, valign: "middle" });
      t(s, lines.map((l, i) => ({ text: l, options: { breakLine: i < lines.length - 1, color: i === 0 && o.sub ? HEX.accent5 : C.text2 } })), { x: x + 0.1, y: y + 0.37, w: w - 0.2, h: h - 0.42, fontSize: 10, paraSpaceAfter: 2 });
    };
    const vline = (x, y1, y2, label, dash) => {
      s.addShape(pres.shapes.LINE, { x, y: y1, w: 0, h: y2 - y1, line: { color: HEX.dk2, width: 1.5, endArrowType: "triangle", dashType: dash ? "dash" : "solid" }, objectName: "Pfeil " + label });
      t(s, label, { x: x + 0.1, y: 2.62, w: 2.4, h: 0.28, fontSize: 10, italic: true, color: HEX.accent4, valign: "middle" });
    };
    const hline = (x1, x2, y, label) => s.addShape(pres.shapes.LINE, { x: x1, y, w: x2 - x1, h: 0, line: { color: HEX.dk2, width: 1.5, endArrowType: "triangle" }, objectName: "Pfeil " + label });

    // top band
    frame(M, 1.3, 2.6, 1.3, "Team und Spieler");
    box(M + 0.1, 1.65, 2.4, 0.85, "Laptop, Game-Client", ["NetBird-VPN 10.98.0.0/16"], { sub: false });
    frame(3.4, 1.3, 5.4, 1.3, "GitHub");
    box(3.5, 1.65, 1.55, 0.85, "Actions", ["Build, Tests, Trivy, CodeQL"]);
    box(5.3, 1.65, 1.55, 0.85, "GHCR", ["Image, nur per Digest"]);
    box(7.1, 1.65, 1.55, 0.85, "Environments", ["Secrets, Freigaben"]);
    hline(5.05, 5.3, 2.07, "Actions zu GHCR");
    frame(9.0, 1.3, W - M - 9.0, 1.3, "Extern");
    box(9.1, 1.65, 1.75, 0.85, "ntfy.sh", ["Alarme aufs Handy"]);
    box(10.95, 1.65, 1.68, 0.85, "Lobby der LV", ["Registrierung"]);

    // cloud band
    frame(M, 2.95, CW, 3.85, "", {});
    t(s, "CloudStack-Projekt team02", { x: 7.8, y: 3.0, w: W - M - 7.8 - 0.15, h: 0.26, fontSize: 11, bold: true, color: HEX.accent4, align: "right", valign: "middle" });
    frame(0.8, 3.3, 9.2, 2.5, "", { fill: "EEF4FB", line: HEX.accent4 });
    t(s, "Netz team02-s2 · 10.1.2.0/24 · öffentliche IP 172.16.20.22, Firewall nur aus dem VPN", { x: 0.95, y: 5.43, w: 8.9, h: 0.3, fontSize: 11, bold: true, color: HEX.accent4, valign: "middle" });
    const cw = 2.05, gap = (9.2 - 0.3 - 4 * cw) / 3, cy = 3.45, ch = 1.9;
    const cx = (i) => 0.95 + i * (cw + gap);
    box(cx(0), cy, cw, ch, "ops", ["10.1.2.10 · 2c2g", "Runner, Prometheus, Grafana, Loki, Alertmanager", "Daten 20 GB"], { fill: "FFF7E0", line: HEX.accent1, big: true });
    box(cx(1), cy, cw, ch, "app-staging", ["10.1.2.30 · 1c1g", "Traefik, 1 Spiel, Postgres", "Daten 10 GB · Port 9182"], { big: true });
    box(cx(2), cy, cw, ch, "app-prod", ["10.1.2.20 · 2c4g", "Traefik, bis zu 10 Spielcontainer, Autoscaler", "Ports 9082–9091"], { big: true });
    box(cx(3), cy, cw, ch, "db-prod", ["10.1.2.21 · 1c1g", "Postgres 17, kein öffentlicher Port", "Daten 10 GB, tägl. Snapshot"], { big: true });
    hline(cx(2) + cw, cx(3), cy + 1.5, "app-prod zu db-prod");
    box(10.25, 3.3, 2.35, 1.55, "Object Storage", ["team02-tfstate: Tofu-State", "team02-backups: Dumps, age-verschlüsselt, Object Lock 14 Tage"], { line: HEX.accent2, fill: "EAF5EE" });
    hline(cx(3) + cw, 10.25, 4.05, "db-prod zu Object Storage");
    box(10.25, 5.0, 2.35, 0.8, "Stufe 1", ["geparkt seit 12.12.: Snapshot + Template"], { dash: true, line: HEX.accent5, fill: C.background2 });
    t(s, "ops deployt per SSH auf app-staging, app-prod und db-prod · app-prod → db-prod: Postgres 5432", { x: 0.8, y: 5.95, w: 9.2, h: 0.3, fontSize: 11, italic: true, color: C.text2, align: "center", valign: "middle" });
    t(s, "Der Runner auf ops holt die Deploy-Jobs von GitHub; alle Deploys laufen von dort", { x: 0.8, y: 6.3, w: 9.2, h: 0.3, fontSize: 11, italic: true, color: C.text2, align: "center", valign: "middle" });

    // links between the bands
    vline(cx(0) + cw / 2, 2.6, cy, "SSH 22, Grafana 3000");
    vline(cx(2) + 0.45, 2.6, cy, "Pull per Digest", true);
    t(s, "Spielzugang für alle Clients über das VPN: 9082–9091 (prod), 9182 (staging)", { x: 10.25, y: 6.0, w: 2.35, h: 0.7, fontSize: 10, italic: true, color: C.accent4 });
  }

  // ================= 4 Ressourcen, RAM und Kosten =================
  {
    const s = slide("Inhalt", SEC[1], "Ressourcen, RAM und Kosten (11)", N(2, "1:00",
      "Alles hier entsteht aus OpenTofu. Kostenbewusstsein heißt für uns: Größen messen statt schätzen. Rechts die Spitzen aus Prometheus während des Lasttests mit 40 Spielern und des Stresstests: app-prod nutzt höchstens etwa die Hälfte seines RAM, ein Spielcontainer höchstens 146 MiB. Darum reicht eine 4-GB-VM für 10 Spiele. Seit Stufe 2 läuft, haben wir die Stufe-1-VM geparkt: Snapshot und Template behalten, VM gelöscht. Das spart die Kosten der VM. Die Kosten und wie wir auf die Zahl kommen, zeigt die nächste Folie."));
    const rows = [
      ["Netz", "team02-s2, isolated, 10.1.2.0/24"],
      ["Public IP", "172.16.20.22 (Source NAT), Firewall nur aus dem VPN"],
      ["VMs", "ops 2c2g · app-prod 2c4g · db-prod 1c1g · app-staging 1c1g"],
      ["Volumes", "Daten 10 + 10 + 20 GB, DB-Volumes täglich als Snapshot"],
      ["Object Storage", "team02-tfstate (State), team02-backups (Object Lock)"],
      ["Stufe 1", "geparkt seit 12.12.: Snapshot + Template, Netz und IP bleiben"],
      ["Kosten (K-01)", `~${eur(COST.total)} €/Monat geschätzt, Herleitung auf der nächsten Folie`],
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

  // ================= 4b Kosten =================
  {
    const E = COST, n = E.n;
    const s = slide("Inhalt", SEC[1], "Kosten (11): so ist die Schätzung entstanden", N(2, "1:00",
      `Stufe 1 kennen wir aus der Abrechnung für den ganzen November: VM ${eur(n.vm)} €, öffentliche IP ${eur(n.ip)} €, Volume ${eur(n.volume)} €, zusammen ${eur(E.s1)} € im Monat. Das ist die einzige echte Preisbasis, denn die Plattform bietet Teams keine Tarif-API. Für Stufe 2 haben wir diese Preise auf unsere Größen übertragen: Die app-prod-VM hat dieselbe Größe wie die Stufe-1-VM und kostet gleich. Ops, Staging und Datenbank sind kleiner; ihren Preis haben wir anteilig nach RAM angesetzt, also ${eur(E.perGB)} € je GB im Monat. Das ist eine Annahme und orange markiert. Die Volumes rechnen wir mit dem gemessenen Preis je GB. Ergebnis: etwa ${eur(E.total)} € im Monat. Hätten wir Stufe 1 weiterlaufen lassen, wären es ${eur(E.both)} €; deshalb ist sie geparkt. Den Schätzwert ersetzen wir durch die Abrechnung, sobald die Plattform die Tage seit dem Go-live verbucht hat.`));
    const hdr = { bold: true, color: C.background1, fill: { color: C.text2 }, fontSize: 12 };
    const cell = { fontSize: 12, color: C.text1 }, num = { ...cell, align: "right" };
    const est = { ...cell, color: C.accent3 };
    const row = (a, b, assumed, s1, s2, bold) => [
      { text: a, options: { ...cell, bold: !!bold } },
      { text: nb(b), options: assumed ? est : cell },
      { text: s1, options: { ...num, bold: !!bold } },
      { text: s2, options: { ...num, bold: true } },
    ];
    s.addTable([
      ["Posten", "Berechnung", "Stufe 1", "Stufe 2"].map((h, i) => ({ text: h, options: { ...hdr, align: i > 1 ? "right" : "left" } })),
      row("VM 2c4g (app-prod)", "gemessen, November", false, eur(E.n.vm), eur(E.vm.prod)),
      row("VM 2c2g (ops)", `${eur(E.n.vm)} ÷ 4 GB × 2 GB`, true, "–", eur(E.vm.ops)),
      row("VM 1c1g (app-staging)", `${eur(E.n.vm)} ÷ 4 GB × 1 GB`, true, "–", eur(E.vm.stg)),
      row("VM 1c1g (db-prod)", `${eur(E.n.vm)} ÷ 4 GB × 1 GB`, true, "–", eur(E.vm.db)),
      row("Volumes", `${V.kosten.stufe2.volumes_gb} GB × ${E.vol.toFixed(3).replace(".", ",")} €/GB (Stufe 1: 20 GB)`, true, eur(E.n.volume), eur(E.s2.vol)),
      row("Öffentliche IP", "gemessen, November", false, eur(E.n.ip), eur(E.s2.ip)),
      row("Summe pro Monat in €", "24/7 laufend", false, eur(E.s1), "~" + eur(E.total), true),
    ], { x: M, y: 1.35, w: 7.7, colW: [2.2, 3.2, 1.0, 1.3], rowH: 0.5, border: { type: "solid", pt: 0.75, color: "D5DDE3" }, valign: "middle", margin: [0.04, 0.1, 0.04, 0.1], objectName: "Kosten Tabelle" });
    t(s, [{ text: "Orange", options: { color: C.accent3, bold: true } }, { text: " = angenommen, nicht gemessen · Quelle: K-01, Quota-Abrechnung 11/2026", options: {} }], { x: M, y: 5.45, w: 7.7, h: 0.3, fontSize: 11, color: C.accent5 });
    const cx = 8.65, cw = W - M - cx;
    const cards = [
      ["FaReceipt", C.accent2, "Gemessen", `November, nur Stufe 1: ${eur(n.vm)} + ${eur(n.ip)} + ${eur(n.volume)} = ${eur(E.s1)} €`],
      ["FaQuestion", C.accent3, "Angenommen", "keine Tarif-API: Preis kleinerer VMs anteilig nach RAM; der vCPU-Anteil fehlt, daher eine Näherung"],
      ["FaSyncAlt", C.accent4, "Wird ersetzt", "durch die Abrechnung nach dem Go-live; die Plattform bucht mit mehreren Tagen Verzug"],
    ];
    for (let i = 0; i < 3; i++) {
      const y = 1.35 + i * 1.3;
      card(s, cx, y, cw, 1.18, C.background2, "Kosten Hinweis " + (i + 1));
      await iconCircle(s, cards[i][0], cx + 0.15, y + 0.12, 0.4, cards[i][1], "FFFFFF", "Kosten Hinweis " + (i + 1) + " Icon");
      t(s, cards[i][2], { x: cx + 0.7, y: y + 0.12, w: cw - 0.85, h: 0.4, fontSize: 14, bold: true, valign: "middle" });
      t(s, cards[i][3], { x: cx + 0.15, y: y + 0.58, w: cw - 0.3, h: 0.58, fontSize: 11, color: C.text2 });
    }
    card(s, M, 5.95, CW, 0.62, C.text2, "Entscheidung Kosten");
    t(s, [{ text: "Stufe 1 parken statt weiterlaufen lassen: ", options: { bold: true } }, { text: `~${eur(E.both)} € → ~${eur(E.total)} € im Monat. Größen aus Messung (M-02), nicht aus Gefühl.`, options: {} }], { x: M + 0.25, y: 5.95, w: CW - 0.5, h: 0.62, color: C.background1, fontSize: 14, valign: "middle" });
  }

  // ================= 5 Infrastructure as Code =================
  pres.addSection({ title: SEC[2] });
  {
    const s = slide("Inhalt", SEC[2], "Infrastructure as Code (8)", N(2, "1:00",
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
    const s = slide("Inhalt", SEC[2], "Sicherheit (5) und Datenschutz (6)", N(3, "1:00",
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
    const s = slide("Inhalt", SEC[2], "Storage und Wiederherstellung (4)", N(3, "1:00",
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
    const s = slide("Inhalt", SEC[2], "Observability (9) und SRE-Grundlagen", N(4, "1:00",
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

  // ================= 9b Grafana: Überblick =================
  {
    const s = slide("Inhalt", SEC[2], "Grafana: Betrieb im Überblick", N(4, "1:00",
      "Das ist unser Betriebs-Dashboard auf der ops-VM, so wie wir es im Alltag nutzen; der Screenshot ist von Prod. Oben die Kennzahlen, die ein Spieler spürt: Ist eine Lobby beitretbar, wie viele Spieler sind online, wie viele Instanzen laufen. Darunter jede Instanz einzeln: läuft sie, ist sie gesund, antwortet der Handshake durch Traefik, steht sie in der Lobby. Das ist die Spiel-Probe von der letzten Folie, hier sichtbar gemacht. Weiter unten CPU und RAM je Container; daraus stammen die 146 MiB je Spielcontainer. Ganz unten die Fehler aus den Logs, die Loki sammelt. Das Dashboard liegt als Code im Repository und wird mit ausgeliefert, niemand klickt es von Hand zusammen."));
    shot(s, "grafana-overview.png", M, 1.3, 8.1, 5.35, "Dashboard „Labyrinth overview“ (uid labyrinth-overview), Zeitraum: Lasttest P-01 am 12.12. 16:00–16:10");
    const cx = M + 8.35, cw = W - M - cx;
    const items = [
      ["FaHeartbeat", "Was der Spieler spürt", "Lobby erreichbar, beitretbare Spiele, Spieler online; 2 Burn-Rate-Alarme aus unseren Lasttests"],
      ["FaPlug", "Jede Instanz einzeln", "läuft, gesund, Handshake durch Traefik, in der Lobby gelistet"],
      ["FaMicrochip", "Weiter unten: Container", `CPU und RAM je Container; Spitze ≤ 146 MiB je Spiel (M-02)`],
      ["FaCode", "Dashboards als Code", "im Repository versioniert, mit der Pipeline ausgeliefert"],
    ];
    for (let i = 0; i < items.length; i++) {
      const y = 1.3 + i * 1.35;
      card(s, cx, y, cw, 1.22, C.background2, "Grafana Hinweis " + (i + 1));
      await iconCircle(s, items[i][0], cx + 0.15, y + 0.18, 0.45, C.accent4, "FFFFFF", "Grafana Hinweis " + (i + 1) + " Icon");
      t(s, items[i][1], { x: cx + 0.75, y: y + 0.12, w: cw - 0.9, h: 0.4, fontSize: 14, bold: true, valign: "middle" });
      t(s, items[i][2], { x: cx + 0.15, y: y + 0.62, w: cw - 0.3, h: 0.55, fontSize: 12, color: C.text2 });
    }
  }

  // ================= 9c Grafana: SLO =================
  {
    const z8 = zw.Z8;
    const s = slide("Inhalt", SEC[2], "Grafana: SLO und Error Budget", N(4, "0:45",
      `Das zweite Dashboard ist das SLO-Dashboard. Links der Verfügbarkeitswert über den gewählten Zeitraum, hier die letzten vier Tage: 99,718 %, unser Ziel ist 99,5 %. Der Zwischenstand aus unserem Nachweis A-01 am 13.12. lag mit ${z8.ergebnis.replace(/ Zwischenstand.*/, "")} noch darunter; je länger die Messung läuft, desto weniger zählen unsere eigenen Tests am Anfang. Daneben das Error Budget: wie viel Ausfall wir uns noch leisten dürfen, und die Burn Rate über eine und sechs Stunden. Auf dieser Burn Rate beruhen die Alarme. Die Lücken im Graphen stammen von unseren eigenen Last- und Neustart-Tests auf Prod. Und weil ein Messwert nur etwas wert ist, wenn er einen Fehler auch sieht, haben wir ihn mit einem absichtlichen Ausfall von 302 Sekunden geprüft: erwartet 0,748, gemessen 0,75.`));
    shot(s, "grafana-slo.png", M, 1.3, 8.1, 5.35, "Dashboard „Labyrinth SLO“ (uid labyrinth-slo), Zeitraum: seit Go-live 12.12. bis heute");
    const cx = M + 8.35, cw = W - M - cx;
    card(s, cx, 1.3, cw, 1.9, C.text2, "SLI Wert");
    t(s, "99,718 %", { x: cx + 0.25, y: 1.45, w: cw - 0.5, h: 0.7, fontSize: 30, bold: true, color: C.background1, fontFace: THEME.head, valign: "middle" });
    t(s, `Dashboard, letzte 4 Tage (16.12.) · Ziel 99,5 %. Zwischenstand A-01 am 13.12.: ${z8.ergebnis.replace(/ Zwischenstand.*/, "")}, Lücken aus unseren eigenen Tests auf Prod`, { x: cx + 0.25, y: 2.2, w: cw - 0.5, h: 0.9, fontSize: 13, color: C.background1 });
    const items = [
      ["FaBullseye", "Error Budget und Burn Rate", "Alarme über 1 h und 6 h, nicht über einzelne Ausreißer"],
      ["FaCheckDouble", "Messung geprüft", "302 s Ausfall auf Staging: erwartet 0,748, gemessen 0,75 (A-01)"],
    ];
    for (let i = 0; i < items.length; i++) {
      const y = 3.4 + i * 1.65;
      card(s, cx, y, cw, 1.5, C.background2, "SLO Hinweis " + (i + 1));
      await iconCircle(s, items[i][0], cx + 0.15, y + 0.18, 0.45, C.accent4, "FFFFFF", "SLO Hinweis " + (i + 1) + " Icon");
      t(s, items[i][1], { x: cx + 0.75, y: y + 0.12, w: cw - 0.9, h: 0.4, fontSize: 14, bold: true, valign: "middle" });
      t(s, items[i][2], { x: cx + 0.15, y: y + 0.65, w: cw - 0.3, h: 0.75, fontSize: 12, color: C.text2 });
    }
  }

  // ================= 10 Verifikation der Zielwerte =================
  pres.addSection({ title: SEC[3] });
  {
    const z8 = zw.Z8;
    const s = slide("Inhalt", SEC[3], "Verifikation der Zielwerte", N(5, "1:00",
      `Die Zielwerte aller Sprecher an einer Stelle. Wie in Stufe 1 hat jeder einen konkreten Test. Was über Stufe 1 hinausgeht: das Bestehenskriterium stand in evidence/INDEX.md, bevor der Test zum ersten Mal lief, und wo möglich gibt es eine Negativkontrolle, also einen absichtlichen Fehler, den der Test erkennen muss. Fehlgeschlagene Läufe bleiben in den Nachweisen stehen. ${nOk} von 8 erreicht. Z8 ${z8.erreicht ? "ist erreicht" : "nicht"}: ${V.zielwerte_fussnote} Wir berichten den gemessenen Wert, weil man ein Kriterium nicht nachträglich ändert. Grenzen offen nennen: Z1 von einem Laptop statt zwei, Z3 ein Lauf statt drei. [Stand ${V.stand}]`));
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
      "OPTIONAL, wie in Stufe 1 ausgeblendet; einblenden, wenn VPN und Zeit es erlauben. Nur Staging, nie Prod. Vorher: VPN an, Env-Datei geladen, demo/two_clients.sh --check grün. Zwei Clients auf „Team02 Staging #1“, Spiel starten, dann im Terminal kill -SEGV 1 im Container game-1 (Befehle in demo/DEMO.md). Die Clients verbinden sich nach etwa 7 s neu, das Spiel geht weiter. Optional Hänger für den Handy-Alarm (dauert ca. 1,5 min) und danach UNBEDINGT zurücksetzen: SIGCONT und Autoscaler-Timer starten. Rückfallebene: Clip bzw. Screenshot links."), true);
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
    const s = slide("Inhalt", SEC[4], "Offene Punkte und Risiken", N(5, "1:00",
      `Zuerst die Punkte, die wir in Stufe 1 angekündigt hatten. Spielstand und hängende Prozesse sind gelöst. Dann die aktuellen Punkte: die Verfügbarkeit unter Ziel, verursacht durch unsere eigenen Tests. Gegen Lobby-Squatting und Nachrichtenfluten in einer offenen Verbindung hilft ohne Änderung am Spiel-Code nur das CPU-Limit; das akzeptieren wir bewusst. Und einige Nachweise sind noch offen. [Stand ${V.stand}]`));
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
    const s = slide("Inhalt dunkel", SEC[4], "Was wir gelernt haben", N(5, "1:15",
      "Fünf Erkenntnisse, die wir mitnehmen. Erstens: Alles war lokal getestet, und trotzdem scheiterte der erste echte Apply an drei Stellen, die nur in der Cloud sichtbar waren. Wir bauen deshalb einen lokalen Boot-Test mit denselben cloud-init-Daten, der solche Fehler früher findet. Zweitens: Auch das Monitoring kann blind sein. cAdvisor sah in der Cloud eineinhalb Stunden lang keine Container, weil die VMs ein neueres Docker hatten als unsere Laptops; aufgefallen ist es nur per Hand. Seitdem gibt es einen Alarm auf fehlende Metriken. Drittens: Eine Messung ist erst glaubwürdig, wenn eine Negativkontrolle zeigt, dass sie einen Fehler auch sieht. Viertens: Tests auf Prod kosten Error Budget, das muss man einplanen; unser Verfügbarkeitswert liegt deshalb unter dem Ziel. Fünftens: Kriterien vorher festlegen und Ergebnisse nachher nicht umdeuten."));
    const y = 1.35, h = 5.1, lw = CW;
    const learn = [
      ["Früh in die Cloud", "Lokale Tests ersetzen den ersten echten Apply nicht: drei Fehler zeigten sich erst dort. Gegenmittel: lokaler Boot-Test mit denselben cloud-init-Daten (B-01…B-05)"],
      ["Auch Monitoring kann blind sein", "cAdvisor sah in der Cloud 1,5 h keine Container, nur per Hand entdeckt; jetzt Alarm auf fehlende Metriken (PM-01)"],
      ["Messung braucht Negativkontrolle", "absichtlicher Ausfall von 302 s: erwartet 0,748, gemessen 0,75; so fanden wir einen Fehler im eigenen SLI (A-01)"],
      ["Tests auf Prod kosten Error Budget", "unsere eigenen Tests drücken die Verfügbarkeit unter das Ziel (Z8); vorher einplanen"],
      ["Kriterien vorher festlegen", "Bestehenskriterium steht im Nachweisverzeichnis, bevor der Test läuft; Fehlschläge bleiben stehen"],
    ];
    s.addShape(pres.shapes.ROUNDED_RECTANGLE, { x: M, y, w: lw, h, rectRadius: 0.08, fill: { color: "2E3E4E" }, line: { color: "4A5B6C", width: 0.75 }, objectName: "Gelernt" });
    for (let i = 0; i < learn.length; i++) {
      const ry = y + 0.2 + i * 0.96;
      await iconCircle(s, "FaLightbulb", M + 0.25, ry + 0.12, 0.5, C.accent1, "FFFFFF", "Erkenntnis " + (i + 1));
      t(s, learn[i][0], { x: M + 1.0, y: ry, w: lw - 1.25, h: 0.36, fontSize: 18, bold: true, color: C.background1, valign: "middle" });
      t(s, learn[i][1], { x: M + 1.0, y: ry + 0.38, w: lw - 1.25, h: 0.55, fontSize: 14, color: "C9D3DB" });
    }
  }

  // ================= 14 Danke =================
  {
    const s = slide("Titel", SEC[4], null, N(5, "Rest",
      "Restzeit für Fragen. Mögliche Rückfragen: Warum kein TLS? (DNS-Name nötig, bewusst auf Stufe 3 verschoben.) Warum Compose statt Kubernetes? (Die Plattform bietet keinen Kubernetes-Dienst; ein Host je Rolle reicht für Stufe 2.) Warum keine Pflicht-Reviewer für Prod? (Freigabe ist der geprüfte, gemergte PR plus „live“ im Code; nachvollziehbar und testbar.) Warum liegt die Verfügbarkeit unter Ziel? (eigene Tests auf Prod; Messwert berichtet, Messfehler behoben.) Wie kommt Stufe 1 zurück? (VM aus dem Template team02-game-01-park-20261212, RUNBOOK.) Wo sind die Nachweise? (cloud-project/stufe2/evidence, jede ID auf den Folien.)"));
    t(s, "Danke! Fragen?", { x: 0.6, y: 2.9, w: 8.5, h: 1.0, fontSize: 44, bold: true, color: C.background1, fontFace: THEME.head, valign: "middle" });
    t(s, "Bericht, Runbook und Nachweise: Branch cloud-project", { x: 0.6, y: 3.95, w: 8.5, h: 0.5, fontSize: 18, color: C.accent1 });
    s.addImage({ data: await icon("FaCloud", HEX.accent1), x: 9.6, y: 2.2, w: 3.0, h: 3.0, altText: "Wolke", objectName: "Wolke" });
  }

  await pres.writeFile({ fileName: OUT });
  await applyTheme(OUT);
  console.log("wrote", OUT);
  console.log("Sprechzeit (130 Wörter/min):", Object.entries(SPEAK).map(([k, v]) => `S${k} ${v.toFixed(1)} min`).join(" · "), "· gesamt", Object.values(SPEAK).reduce((a, b) => a + b, 0).toFixed(1), "min");
  if (MISSING.length) console.log("Screenshots fehlen:", MISSING.join(", "));
})().catch((e) => { console.error(e); process.exit(1); });
