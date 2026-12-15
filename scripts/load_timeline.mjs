// (^ticket(1018), 12-14) Where a game slide's load goes, in real Chrome: open the slide cold, and time it to its
// livelit's first frame (hazelLivelitTicks.n >= 1), with
//   - the navigation's and the scripts' timings (Performance API),
//   - the page's benchmark timeline (globalThis.hazelBenchMarks, set before any script runs: Util.BenchMarks marks
//     every update, calculate, statics, view, worker post and the worker's own steps),
//   - the moments the livelit's element, its canvas and the end of the spinner appear,
//   - the main thread's long tasks,
//   - with PROFILE=1, CPU profiles of the page and its worker (as slide_check.mjs).
// REPEAT=n opens the slide n times, each in a fresh browser, and prints each time to the first frame.
//   node scripts/load_timeline.mjs http://localhost:8111 out-dir slug
import fs from "node:fs";
import path from "node:path";
import puppeteer from "puppeteer-core";
const [base, out, slug] = process.argv.slice(2);
const repeat = +(process.env.REPEAT || 1), bench = !!process.env.BENCH;
fs.mkdirSync(out, { recursive: true });
const firsts = [];
/* the cost after the first frame: the worker's first result reaching the page, its posts, the long tasks and the frame
   times in the 5 s after it, and the editor's load list (hazelLoadTimeline, which ends at the editor's first frame) */
const after = (r, first) => {
  const end = first + 5000, m = r.marks;
  const res = m.find((x) => x.what === "worker message handled" && x.kind === "result");
  const posts = m.filter((x) => x.what === "post to worker").map((x) => [Math.round(x.at - first), Math.round(x.ms), x.bytes]);
  const lt = r.events.filter((e) => e.what === "longtask" && e.at >= first && e.at < end);
  const fr = r.frames.filter((t) => t >= first && t < end);
  const gaps = fr.slice(1).map((t, i) => t - fr[i]).sort((a, b) => a - b);
  const q = (p) => gaps.length ? Math.round(gaps[Math.min(gaps.length - 1, Math.floor(p * gaps.length))]) : -1;
  const calcs_after = m.filter((x) => x.what === "calculate" && x.at > first && x.at < end).map((x) => Math.round(x.ms));
  const views_after = m.filter((x) => x.what === "view" && x.at > first && x.at < end).map((x) => Math.round(x.ms));
  // the answer to the last request posted (the one the page shows), on the page
  const lastId = Math.max(-1, ...m.filter((x) => x.what === "post to worker").map((x) => x.id));
  const resLast = m.find((x) => x.what === "worker message handled" && x.kind === "result" && x.id === lastId);
  return { result_after: res ? Math.round(res.at + res.ms - first) : -1,
    result_last_after: resLast ? Math.round(resLast.at + resLast.ms - first) : -1, posts, calcs_after, views_after,
    lt5_n: lt.length, lt5_ms: Math.round(lt.reduce((a, e) => a + e.ms, 0)), lt5_max: Math.round(Math.max(0, ...lt.map((e) => e.ms))),
    fr5_n: fr.length, fr5_p50: q(0.5), fr5_p95: q(0.95), fr5_max: gaps.length ? Math.round(gaps[gaps.length - 1]) : -1,
    fr5_over50: gaps.filter((g) => g > 50).length,
    load: r.timeline ? Object.fromEntries(r.timeline.phases.map((p) => [p.name, Math.round(p.ms)])) : null,
    load_total: r.timeline ? Math.round(r.timeline.total) : -1 };
};
for (let run = 1; run <= repeat; run++) {
  const browser = await puppeteer.launch({ executablePath: process.env.CHROME || "/usr/bin/google-chrome", headless: true,
    args: ["--no-sandbox", "--window-size=1500,1000"], protocolTimeout: 900000 });
  const page = await browser.newPage();
  await page.setViewport({ width: 1500, height: 1000 });
  await page.evaluateOnNewDocument((bench) => {
    if (bench) globalThis.hazelBenchMarks = [];
    const ev = (globalThis.__loadEvents = []);
    const at = (what) => ev.push({ what, at: performance.now() });
    try { new PerformanceObserver((l) => { for (const e of l.getEntries()) ev.push({ what: "longtask", at: e.startTime, ms: e.duration }); })
            .observe({ type: "longtask", buffered: true }); } catch (_) {}
    const W = globalThis.Worker;
    if (W) globalThis.Worker = class extends W {
      constructor(...a) { super(...a); at("worker created");
        this.addEventListener("message", (m) => { const d = m.data; ev.push({ what: "worker → page", at: performance.now(),
          bytes: typeof d === "string" ? d.length : d && d.byteLength || 0 }); }); }
      postMessage(d, ...r) { const t = performance.now(); super.postMessage(d, ...r);
        ev.push({ what: "page → worker", at: t, ms: performance.now() - t, bytes: typeof d === "string" ? d.length : d && d.byteLength || 0 }); }
    };
    const seen = {};
    const poll = () => {
      const ll = document.querySelector(".user-livelit");
      if (ll && !seen.ll) { seen.ll = 1; at("livelit element"); }
      if (ll && !seen.cv && ll.querySelector("canvas")) { seen.cv = 1; at("livelit canvas"); }
      if (!seen.sp && document.readyState !== "loading" && !document.querySelector(".loading")) { seen.sp = 1; at("spinner gone"); }
      const t = globalThis.hazelLivelitTicks;
      if (t && t.n >= 1 && !seen.t1) { seen.t1 = 1; at("first frame"); }
      if (!seen.t1 || !seen.sp) requestAnimationFrame(poll); else setTimeout(() => {}, 0);
    };
    requestAnimationFrame(poll);
    /* every animation frame's time, for the frame times after the first frame */
    const frames = (globalThis.__frames = []);
    const tick = (t) => { frames.push(t); requestAnimationFrame(tick); };
    requestAnimationFrame(tick);
    document.addEventListener("DOMContentLoaded", () => at("DOMContentLoaded"));
  }, bench);
  const cdp = process.env.PROFILE && run === 1 ? await page.createCDPSession() : null;
  if (cdp) { await cdp.send("Profiler.enable"); await cdp.send("Profiler.setSamplingInterval", { interval: 2000 }); await cdp.send("Profiler.start"); }
  const workerProfiles = [];
  if (cdp) page.on("workercreated", async (w) => {
    try { const c = w.client; await c.send("Profiler.enable"); await c.send("Profiler.setSamplingInterval", { interval: 2000 });
          await c.send("Profiler.start"); workerProfiles.push({ url: w.url(), c }); } catch (e) { console.log("worker profile:", e.message); }
  });
  const t0 = Date.now();
  await page.goto(`${base}/?slide=${slug}&fresh=1`, { waitUntil: "domcontentloaded", timeout: 120000 });
  try { await page.waitForFunction(() => globalThis.hazelLivelitTicks && globalThis.hazelLivelitTicks.n >= 1, { polling: 100, timeout: 600000 }); }
  catch (e) { console.log("no first frame:", e.message); }
  const wall = (Date.now() - t0) / 1000;
  // the worker's timeline comes after its result; AFTER (ms, default 6500) covers the first 5 s after the first frame
  await new Promise((r) => setTimeout(r, +(process.env.AFTER || 6500)));
  if (cdp) {
    const { profile } = await cdp.send("Profiler.stop");
    fs.writeFileSync(path.join(out, `${slug}-load.cpuprofile`), JSON.stringify(profile));
    let wi = 0;
    for (const { c } of workerProfiles) {
      try { const { profile: wp } = await c.send("Profiler.stop"); wi++;
            fs.writeFileSync(path.join(out, `${slug}-load-worker${wi}.cpuprofile`), JSON.stringify(wp)); } catch (e) { console.log("worker profile stop:", e.message); }
    }
  }
  const r = await page.evaluate(() => {
    const nav = performance.getEntriesByType("navigation")[0] || {};
    const res = performance.getEntriesByType("resource").filter((e) => /\.js($|\?)|\.css|\.wasm/.test(e.name))
      .map((e) => ({ name: e.name.split("/").pop(), start: e.startTime, end: e.responseEnd, bytes: e.transferSize || e.encodedBodySize }));
    return { origin: performance.timeOrigin, nav: { responseEnd: nav.responseEnd, domInteractive: nav.domInteractive, dcl: nav.domContentLoadedEventEnd, load: nav.loadEventEnd },
      res, events: globalThis.__loadEvents, marks: globalThis.hazelBenchMarks || [], frames: globalThis.__frames || [],
      timeline: globalThis.hazelLoadTimeline || null };
  });
  const first = (r.events.find((e) => e.what === "first frame") || {}).at;
  firsts.push(first);
  console.log(`== run ${run}: first frame at ${(first / 1000).toFixed(2)} s after navigation (puppeteer wall ${wall.toFixed(1)} s)`);
  if (bench) {
    // one line of phases (ms) per run: the first of each mark, before the first frame
    const one = (w) => r.marks.find((m) => m.what === w && m.at <= first);
    const ms = (w) => { const m = one(w); return m ? Math.round(m.ms) : -1; };
    const at = (w) => { const m = one(w); return m ? Math.round(m.at) : -1; };
    const views = r.marks.filter((m) => m.what === "view" && m.at <= first).map((m) => Math.round(m.ms));
    const calcs = r.marks.filter((m) => m.what === "calculate" && m.at <= first).map((m) => Math.round(m.ms));
    console.log(`PHASES ${JSON.stringify({ label: process.env.LABEL || "", first: Math.round(first), modules_at: at("boot: modules initialized"), theme: at("boot: model loaded") - at("boot: IndexedDB loaded"),
      model: ms("boot: model loaded"), calc0: Math.max(ms("boot: first calculate, no dynamics"), ms("boot: first calculate")), statics: ms("statics"), views, calcs,
      post: ms("post to worker"), bytes: (one("post to worker") || {}).bytes, ...after(r, first) })}`);
  }
  if (run === 1) {
    fs.writeFileSync(path.join(out, `${slug}-timeline.json`), JSON.stringify(r));
    console.log("navigation:", JSON.stringify(r.nav));
    for (const x of r.res) console.log(`  resource ${x.name}: ${x.start.toFixed(0)}–${x.end.toFixed(0)} ms, ${x.bytes} B`);
    const rows = [...r.events, ...r.marks.map((m) => ({ ...m, what: "bm " + m.what }))].sort((a, b) => a.at - b.at);
    for (const e of rows) {
      if (e.at > first + 5000) break;
      if (e.what === "longtask" && e.ms < 100) continue;
      if (e.what.startsWith("bm ") && !(e.ms >= 15) && !/boot|post|worker|answer|request/.test(e.what)) continue;
      const rest = Object.entries(e).filter(([k]) => !["what", "at", "ms"].includes(k)).map(([k, v]) => `${k}=${typeof v === "number" ? Math.round(v) : v}`).join(" ");
      console.log(`${(e.at / 1000).toFixed(3).padStart(8)} s ${e.ms !== undefined ? (e.ms.toFixed(0) + " ms").padStart(9) : "         "}  ${e.what} ${rest}`);
    }
    const sum = new Map();
    for (const m of r.marks) if (m.at <= first && m.ms !== undefined) { const s = sum.get(m.what) || [0, 0]; s[0]++; s[1] += m.ms; sum.set(m.what, s); }
    console.log("benchmark marks before the first frame, summed (count, ms):");
    for (const [k, [n, ms]] of [...sum].sort((a, b) => b[1][1] - a[1][1]).slice(0, 60)) console.log(`  ${ms.toFixed(0).padStart(7)} ms  x${n}  ${k}`);
  }
  await browser.close();
}
console.log("first frames (s):", firsts.map((f) => (f / 1000).toFixed(2)).join(" "));
