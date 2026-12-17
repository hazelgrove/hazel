// The loading screen's list of the load's phases (index.html, LoadTimeline.re), in real Chrome: open a page cold,
// screenshot the loading screen as often as the page lets the browser draw, then the page once the editor's first
// frame is drawn (the list in its corner), and print window.hazelLoadTimeline.
//   node scripts/load_screen_check.mjs http://localhost:8000 out-dir
import fs from "node:fs";
import path from "node:path";
import puppeteer from "puppeteer-core";
const [base, out] = process.argv.slice(2);
fs.mkdirSync(out, { recursive: true });
const name = "home";
const browser = await puppeteer.launch({ executablePath: process.env.CHROME || "/usr/bin/google-chrome", headless: true,
  args: ["--no-sandbox", "--window-size=1500,1000"], protocolTimeout: 900000 });
const page = await browser.newPage();
await page.setViewport({ width: 1500, height: 1000 });
const logs = [];
page.on("console", (m) => logs.push(`${m.type()}: ${m.text().slice(0, 300)}`));
page.on("pageerror", (e) => logs.push("pageerror: " + String(e.message || e).slice(0, 300)));
// Always the home page: Hazel has no URL parameter that opens a slide.
const url = `${base}/`;
const t0 = Date.now();
await page.goto(url, { waitUntil: "domcontentloaded", timeout: 120000 });
// While the page loads, a screenshot waits for the browser to draw a frame; inside the load's long tasks it cannot,
// so the screenshots land where the page yields. Each is kept with what the list said.
const shots = [];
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
try { await page.waitForFunction(() => globalThis.hazelLoadTimeline && globalThis.hazelLoadTimeline.done, { polling: 100, timeout: 600000 }); }
catch (e) { console.log("the list never finished:", e.message); }
await new Promise((r) => setTimeout(r, 300));
const done = path.join(out, `${name}-loaded.png`);
await page.screenshot({ path: done });
const r = await page.evaluate(() => ({ timeline: globalThis.hazelLoadTimeline,
  text: (document.getElementById("load-timeline") || {}).innerText || null }));
console.log(`[${((Date.now() - t0) / 1000).toFixed(1)} s] ${path.basename(done)}: ${(r.text || "").replace(/\n/g, " | ")}`);
console.log("window.hazelLoadTimeline =", JSON.stringify(r.timeline));
const T = r.timeline;
if (T && T.phases) {
  for (const p of T.phases) console.log(`  ${p.name.padEnd(22)} ${(p.ms / 1000).toFixed(2).padStart(7)} s   (from ${(p.start / 1000).toFixed(2)} s)`);
  console.log(`  ${"total, first frame".padEnd(22)} ${(T.total / 1000).toFixed(2).padStart(7)} s`);
}
fs.writeFileSync(path.join(out, `${name}-timeline.json`), JSON.stringify({ url, shots, ...r }, null, 1));
console.log("console:");
for (const l of logs.slice(0, 40)) console.log("  " + l);
await browser.close();
if (!T || !T.done) process.exit(1);
