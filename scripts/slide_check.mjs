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
  args: ["--no-sandbox", "--window-size=1500,1000"], protocolTimeout: 900000 });
const page = await browser.newPage();
await page.setViewport({ width: 1500, height: 1000 });
const logs = [];
page.on("console", (m) => { const t = m.text(); if (/livelit|jit|subs|LivelitProj|rror|overflow/i.test(t)) logs.push(`${m.type()}: ${t.slice(0, 400)}`); });
page.on("pageerror", (e) => logs.push("pageerror: " + String(e.message || e).slice(0, 400)));
// (PROFILE=1; 12-12: Gnome World took 220 s to load in Chrome, 377 s in Firefox) a CPU profile of the load, from before
// the navigation until the livelit draws: written whole, and its self time summed by function and by the function's
// callers' chain (top 40 each) in the log
const cdp = process.env.PROFILE ? await page.createCDPSession() : null;
if (cdp) { await cdp.send("Profiler.enable"); await cdp.send("Profiler.setSamplingInterval", { interval: 5000 }); await cdp.send("Profiler.start"); }
// (run 48997077115: the main thread idle 81% of a 600 s load; the evaluation runs in a worker) each worker's profile too
const workerProfiles = [];
if (cdp) page.on("workercreated", async (w) => {
  try { const c = w.client; await c.send("Profiler.enable"); await c.send("Profiler.setSamplingInterval", { interval: 5000 });
        await c.send("Profiler.start"); workerProfiles.push({ url: w.url(), c }); } catch (e) { console.log("worker profile:", e.message); }
});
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
try { await page.waitForFunction(() => !document.querySelector(".loading") && document.querySelector(".user-livelit"), { polling: 500, timeout: 600000 }); }
catch (e) { console.log("no livelit:", e.message); }
if (cdp) {
  const summarize = (profile, label) => {
  const byId = new Map(profile.nodes.map((n) => [n.id, n]));
  const parent = new Map();
  for (const n of profile.nodes) for (const c of n.children || []) parent.set(c, n.id);
  const dt = new Map();
  profile.samples.forEach((id, i) => dt.set(id, (dt.get(id) || 0) + (profile.timeDeltas[i] || 0)));
  const name = (n) => `${n.callFrame.functionName || "(anon)"} ${(n.callFrame.url || "").split("/").pop()}:${n.callFrame.lineNumber + 1}`;
  const self = new Map(), total = new Map();
  for (const [id, us] of dt) {
    const n = byId.get(id); self.set(name(n), (self.get(name(n)) || 0) + us);
    const seen = new Set();
    for (let c = id; c !== undefined; c = parent.get(c)) { const k = name(byId.get(c)); if (!seen.has(k)) { seen.add(k); total.set(k, (total.get(k) || 0) + us); } }
  }
  const all = [...dt.values()].reduce((a, b) => a + b, 0);
  const top = (m) => [...m].sort((a, b) => b[1] - a[1]).slice(0, 40).map(([k, us]) => `  ${(us / 1e6).toFixed(1).padStart(7)} s ${(100 * us / all).toFixed(1).padStart(5)}%  ${k}`).join("\n");
  console.log(`profile of the load, ${label}: ${(all / 1e6).toFixed(1)} s sampled\nself time:\n${top(self)}\ntotal time (function and what it calls):\n${top(total)}`);
  };
  const { profile } = await cdp.send("Profiler.stop");
  fs.writeFileSync(path.join(out, `${slug}-load.cpuprofile`), JSON.stringify(profile));
  summarize(profile, "main thread");
  let wi = 0;
  for (const { url, c } of workerProfiles) {
    try { const { profile: wp } = await c.send("Profiler.stop"); wi++;
          fs.writeFileSync(path.join(out, `${slug}-load-worker${wi}.cpuprofile`), JSON.stringify(wp));
          summarize(wp, `worker ${wi} ${url.split("/").pop()}`); } catch (e) { console.log("worker profile stop:", e.message); }
  }
}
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
