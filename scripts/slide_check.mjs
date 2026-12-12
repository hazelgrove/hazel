// (^ticket(1018)) A game slide in real Chrome (GitHub's runner; the browser pane's stack is smaller and overflows on the
// big game slides): load it cold, wait for its livelit to draw, then hold keys in turn (each a while), and report the
// frame counters (hazelLivelitTicks), the foreign store's (hazelLivelitAside), every console line about livelits or
// hazel-jit, and a screenshot after each step.
//   node scripts/slide_check.mjs http://localhost:8111 out-dir slug "key:ms,key:ms,..."
import fs from "node:fs";
import path from "node:path";
import puppeteer from "puppeteer-core";
const [base, out, slug, plan = "none:3000"] = process.argv.slice(2);
fs.mkdirSync(out, { recursive: true });
const browser = await puppeteer.launch({ executablePath: process.env.CHROME || "/usr/bin/google-chrome", headless: true,
  args: ["--no-sandbox", "--window-size=1500,1000"], protocolTimeout: 180000 });
const page = await browser.newPage();
await page.setViewport({ width: 1500, height: 1000 });
const logs = [];
page.on("console", (m) => { const t = m.text(); if (/livelit|jit|subs|LivelitProj|rror|overflow/i.test(t)) logs.push(`${m.type()}: ${t.slice(0, 400)}`); });
page.on("pageerror", (e) => logs.push("pageerror: " + String(e.message || e).slice(0, 400)));
const t0 = Date.now();
await page.goto(`${base}/?slide=${slug}&fresh=1`, { waitUntil: "domcontentloaded", timeout: 120000 });
const state = async (label) => {
  const s = await page.evaluate(() => {
    const ll = document.querySelector(".user-livelit");
    return { title: document.title, text: ll ? ll.innerText.slice(0, 200) : null, canvases: ll ? ll.querySelectorAll("canvas").length : 0,
      errors: (document.querySelector(".tab-status-indicator.has-errors") || {}).title || null,
      ticks: globalThis.hazelLivelitTicks ? JSON.parse(JSON.stringify(globalThis.hazelLivelitTicks)) : null,
      aside: globalThis.hazelLivelitAside ? JSON.parse(JSON.stringify(globalThis.hazelLivelitAside)) : null };
  }).catch((e) => ({ error: e.message }));
  console.log(`[${((Date.now() - t0) / 1000).toFixed(1)} s] ${label}: ${JSON.stringify(s)}`);
  const ll = await page.$(".user-livelit");
  if (ll) await ll.screenshot({ path: path.join(out, `${slug}-${label}.png`) }).catch((e) => console.log("shot:", e.message));
  return s;
};
try { await page.waitForFunction(() => !document.querySelector(".loading") && document.querySelector(".user-livelit"), { polling: 500, timeout: 120000 }); }
catch (e) { console.log("no livelit:", e.message); }
await new Promise((r) => setTimeout(r, 8000));
await state("loaded");
const focus = await page.$(".user-livelit [tabindex='0']");
if (focus) await focus.click().catch(() => {});
let i = 0;
for (const step of plan.split(",")) {
  const [key, ms] = step.split(":"); i++;
  if (key !== "none") await page.keyboard.down(key);
  await new Promise((r) => setTimeout(r, +ms));
  if (key !== "none") await page.keyboard.up(key);
  await state(`${i}-${key}`);
}
console.log("console:\n  " + logs.slice(0, 60).join("\n  "));
await browser.close();
