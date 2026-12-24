// The loading screen's list of the load's phases (index.html, LoadTimeline.re), in real Chrome: open a page cold,
// screenshot the loading screen as often as the page lets the browser draw, then the page once the editor's first
// frame is drawn, and print window.hazelLoadTimeline. Four loads: the plain address (the list goes with the loading
// screen and nothing is logged), ?hud (the finished list moves to the page's corner and is logged as a table),
// ?hud with an unsupported-browser warning held before clicking "Try Hazel anyway" (counted as its own "browser
// warning" phase), and ?hud in a background tab (finishes without waiting for a frame).
//   node scripts/load_screen_check.mjs http://localhost:8000 out-dir
import fs from "node:fs";
import path from "node:path";
import puppeteer from "puppeteer-core";
const [base, out] = process.argv.slice(2);
fs.mkdirSync(out, { recursive: true });
const browser = await puppeteer.launch({ executablePath: process.env.CHROME || "/usr/bin/google-chrome", headless: true,
  args: ["--no-sandbox", "--window-size=1500,1000"], protocolTimeout: 900000 });
let failed = false;
const cases = [
  { name: "home", url: `${base}/`, hud: false },
  { name: "home-hud", url: `${base}/?hud`, hud: true },
  { name: "browser-warning", url: `${base}/?hud`, hud: true, warningHoldMs: 1500 },
  { name: "background", url: `${base}/?hud`, hud: true, background: true },
];
// Always the home page: Hazel has no URL parameter that opens a slide.
for (const { name, url, hud, warningHoldMs, background } of cases) {
// Its own context, so each load is as cold as the first (no HTTP cache, no saved state).
const context = await browser.createBrowserContext();
let front = null;
if (background) { front = await context.newPage(); await front.goto("about:blank"); }
const page = await context.newPage();
await page.setViewport({ width: 1500, height: 1000 });
if (warningHoldMs) await page.evaluateOnNewDocument(() => { delete HTMLElement.prototype.showPopover; });
if (front) await front.bringToFront();
const logs = [];
page.on("console", (m) => logs.push(`${m.type()}: ${m.text().slice(0, 300)}`));
page.on("pageerror", (e) => logs.push("pageerror: " + String(e.message || e).slice(0, 300)));
const t0 = Date.now();
await page.goto(url, { waitUntil: "domcontentloaded", timeout: 120000 });
const shots = [];
if (warningHoldMs) {
  await page.waitForSelector(".hazel-bc-button", { timeout: 60000 });
  await new Promise((r) => setTimeout(r, warningHoldMs));
  await page.click(".hazel-bc-button");
} else if (!background) {
  // While the page loads, a screenshot waits for the browser to draw a frame; inside the load's long tasks it cannot,
  // so the screenshots land where the page yields. Each is kept with what the list said.
  for (let i = 0; i < 60; i++) {
    const s = await page.evaluate(() => {
      const T = globalThis.hazelLoadTimeline, el = document.getElementById("load-timeline");
      return { done: !!(T && T.done), loading: !!document.querySelector(".loading"), text: el ? el.innerText.replace(/\n/g, " | ") : null };
    }).catch((e) => ({ error: e.message }));
    if (s.done || !s.loading) break;
    const file = path.join(out, `${name}-loading-${String(i).padStart(2, "0")}.png`);
    await page.screenshot({ path: file });
    const at = ((Date.now() - t0) / 1000).toFixed(1);
    shots.push({ file, at, text: s.text });
    console.log(`[${at} s] ${path.basename(file)}: ${s.text}`);
    await new Promise((r) => setTimeout(r, 250));
  }
}
try { await page.waitForFunction(() => globalThis.hazelLoadTimeline && globalThis.hazelLoadTimeline.done, { polling: 100, timeout: 600000 }); }
catch (e) { console.log("the list never finished:", e.message); }
await new Promise((r) => setTimeout(r, 300));
const r = await page.evaluate(() => ({ timeline: globalThis.hazelLoadTimeline, hidden: document.hidden,
  text: (document.getElementById("load-timeline") || {}).innerText || null }));
if (!background) {
  const done = path.join(out, `${name}-loaded.png`);
  await page.screenshot({ path: done });
  console.log(`[${((Date.now() - t0) / 1000).toFixed(1)} s] ${path.basename(done)}: ${(r.text || "").replace(/\n/g, " | ")}`);
} else {
  console.log(`[${((Date.now() - t0) / 1000).toFixed(1)} s] ${name} (hidden=${r.hidden}): ${(r.text || "").replace(/\n/g, " | ")}`);
}
console.log("window.hazelLoadTimeline =", JSON.stringify(r.timeline));
const T = r.timeline;
if (T && T.phases) {
  for (const p of T.phases) console.log(`  ${p.name.padEnd(22)} ${(p.ms / 1000).toFixed(2).padStart(7)} s   (from ${(p.start / 1000).toFixed(2)} s)`);
  console.log(`  ${"total, first frame".padEnd(22)} ${(T.total / 1000).toFixed(2).padStart(7)} s`);
}
fs.writeFileSync(path.join(out, `${name}-timeline.json`), JSON.stringify({ url, shots, ...r }, null, 1));
console.log("console:");
for (const l of logs.slice(0, 40)) console.log("  " + l);
await context.close();
if (!T || !T.done) { console.log(`FAIL ${name}: the timeline never finished`); failed = true; }
const card = r.text !== null, table = logs.some((l) => l.includes("load: first frame at"));
if (card !== hud) { console.log(`FAIL ${name}: the corner list is ${card ? "shown" : "not shown"}`); failed = true; }
if (table !== hud) { console.log(`FAIL ${name}: the console table is ${table ? "logged" : "not logged"}`); failed = true; }
if (warningHoldMs && T && T.phases) {
  const i = T.phases.findIndex((p) => p.name === "browser warning");
  const bw = T.phases[i];
  if (!bw) { console.log(`FAIL ${name}: missing "browser warning" phase`); failed = true; }
  else {
    if (bw.ms < warningHoldMs - 200) { console.log(`FAIL ${name}: "browser warning" lasted ${bw.ms} ms, expected >= ${warningHoldMs - 200} ms`); failed = true; }
    if (i === 0 || T.phases[i + 1]?.name !== "reading saved state") { console.log(`FAIL ${name}: "browser warning" is out of order`); failed = true; }
    if (T.total < bw.start + bw.ms - 1) { console.log(`FAIL ${name}: total ${T.total} ms does not span from navigation`); failed = true; }
  }
}
if (background && T && T.phases) {
  if (!r.hidden) { console.log(`FAIL ${name}: tab was not hidden when the timeline finished`); failed = true; }
  if (T.phases.some((p) => p.name === "drawing")) { console.log(`FAIL ${name}: waited for "drawing" in a hidden tab`); failed = true; }
}
}
await browser.close();
if (failed) process.exit(1);
