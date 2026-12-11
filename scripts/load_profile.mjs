// Where a slide's load goes (^ticket(1006)): each slide loaded cold in Chrome, with a CPU profile of the page and of
// every worker it starts, from navigation until the slide is drawn. Each sample is mapped through the build's inline
// source map to its .re/.ml file and function, then totalled: self time, and inclusive time (a sample counts once
// for every file on its stack), so a phase (parsing, statics, elaboration, evaluation, livelits, the view) shows as
// the files it lives in.
//
//   node scripts/load_profile.mjs http://localhost:8111 _build/default/src/web/www out-dir slug [slug ...]
//
// Writes out-dir/<slug>.<target>.cpuprofile.gz, out-dir/summary.json and out-dir/summary.md.
// Needs puppeteer-core and source-map-js, and Chrome at $CHROME (GitHub's Ubuntu runners have google-chrome).
import fs from "node:fs";
import path from "node:path";
import zlib from "node:zlib";
import puppeteer from "puppeteer-core";
import { SourceMapConsumer } from "source-map-js";

const [base, www, out, ...slugs] = process.argv.slice(2);
fs.mkdirSync(out, { recursive: true });

// the inline source maps of the page's two scripts, read once
const maps = {};
for (const f of ["hazel.js", "worker.js"]) {
  const p = path.join(www, f);
  if (!fs.existsSync(p)) continue;
  const src = fs.readFileSync(p, "utf8");
  const m = src.match(/\/\/# sourceMappingURL=data:application\/json;(?:charset=utf-8;)?base64,([A-Za-z0-9+/=]+)\s*$/);
  if (!m) { console.log(`${f}: no inline source map; samples stay as JS positions`); continue; }
  maps[f] = new SourceMapConsumer(JSON.parse(Buffer.from(m[1], "base64").toString("utf8")));
  console.log(`${f}: ${(src.length / 1e6).toFixed(1)} MB, source map read`);
}

const where = (cf) => {
  const file = cf.url.split("/").pop().split("?")[0];
  const special = { "(idle)": "(idle)", "(program)": "(program)", "(garbage collector)": "(gc)", "(root)": "(root)" }[cf.functionName];
  if (special) return { file: special, fn: special };
  const m = maps[file];
  if (m && cf.lineNumber >= 0) {
    const o = m.originalPositionFor({ line: cf.lineNumber + 1, column: cf.columnNumber });
    if (o.source) return { file: o.source.replace(/^.*?\/(src\/|_build\/default\/)/, "$1").replace(/^\.\.\//g, ""), fn: `${o.name || cf.functionName || "?"}:${o.line}` };
  }
  if (!cf.url) return { file: "(native)", fn: cf.functionName || "(anonymous)" };
  return { file: file || cf.url, fn: cf.functionName || "(anonymous)" };
};

const summarize = (profile) => {
  const byId = new Map(profile.nodes.map((n) => [n.id, n]));
  const parent = new Map();
  for (const n of profile.nodes) for (const c of n.children || []) parent.set(c, n.id);
  const loc = new Map(profile.nodes.map((n) => [n.id, where(n.callFrame)]));
  const selfFile = {}, selfFn = {}, inclFile = {};
  let total = 0;
  profile.samples.forEach((id, i) => {
    const dt = (profile.timeDeltas[i] || 0) / 1000;
    total += dt;
    const l = loc.get(id);
    selfFile[l.file] = (selfFile[l.file] || 0) + dt;
    const k = `${l.file} ${l.fn}`;
    selfFn[k] = (selfFn[k] || 0) + dt;
    const seen = new Set();
    for (let p = id; p !== undefined; p = parent.get(p)) {
      const f = loc.get(p).file;
      if (!seen.has(f)) { seen.add(f); inclFile[f] = (inclFile[f] || 0) + dt; }
    }
  });
  const top = (o, k) => Object.entries(o).sort((a, b) => b[1] - a[1]).slice(0, k).map(([name, ms]) => ({ name, ms: Math.round(ms) }));
  return { total_ms: Math.round(total), self_by_file: top(selfFile, 40), self_by_fn: top(selfFn, 60), incl_by_file: top(inclFile, 60) };
};

const browser = await puppeteer.launch({
  executablePath: process.env.CHROME || "/usr/bin/google-chrome",
  headless: true,
  args: ["--no-sandbox", "--window-size=1600,1000"],
});
const results = [];
for (const slug of slugs) {
  const ctx = await browser.createBrowserContext();
  const page = await ctx.newPage();
  await page.setViewport({ width: 1600, height: 1000 });
  const sessions = [];
  const start = async (name, s) => {
    await s.send("Profiler.enable");
    await s.send("Profiler.setSamplingInterval", { interval: 250 });
    await s.send("Profiler.start");
    sessions.push({ name, s });
  };
  page.on("workercreated", (w) => start(`worker${sessions.length}`, w.client).catch((e) => console.log("worker profile:", e.message)));
  await start("page", await page.target().createCDPSession());
  const url = `${base}/?${slug ? `slide=${slug}&` : ""}fresh=1&frames=timer`;
  const t0 = Date.now();
  await page.goto(url, { waitUntil: "domcontentloaded", timeout: 120000 });
  const tDom = Date.now() - t0;
  // drawn: the page's own loading screen gone, and (on a livelit slide) a livelit drawn with no livelit error
  let tReady = null, err = null;
  try {
    await page.waitForFunction(
      () => !document.querySelector(".loading") &&
        (!location.search.includes("slide=livelits") || document.querySelector(".user-livelit svg, .user-livelit canvas, .user-livelit hazel-canvas, .user-livelit table")),
      { polling: 250, timeout: 240000 });
    tReady = Date.now() - t0;
  } catch (e) { err = e.message; }
  await new Promise((r) => setTimeout(r, 1500)); // the first frames after the draw
  const counts = await page.evaluate(() => ({
    livelits: document.querySelectorAll(".user-livelit").length,
    errors: [...document.querySelectorAll(".livelit-user-error")].map((e) => e.textContent.slice(0, 120)),
    jit: globalThis.hazelJit ? JSON.parse(JSON.stringify(globalThis.hazelJit)) : null,
    title: document.title,
  })).catch((e) => ({ error: e.message }));
  const targets = {};
  for (const { name, s } of sessions) {
    try {
      const { profile } = await s.send("Profiler.stop");
      fs.writeFileSync(path.join(out, `${slug || "start"}.${name}.cpuprofile.gz`), zlib.gzipSync(JSON.stringify(profile)));
      targets[name] = summarize(profile);
    } catch (e) { targets[name] = { error: e.message }; }
  }
  const r = { slug, url, dom_ms: tDom, ready_ms: tReady, wait_error: err, counts, targets };
  results.push(r);
  console.log(`\n== ${slug || "(start page)"}: dom ${tDom} ms, drawn ${tReady} ms${err ? ` (${err})` : ""}`);
  for (const [name, t] of Object.entries(targets)) {
    if (t.error) { console.log(`  ${name}: ${t.error}`); continue; }
    console.log(`  ${name}: ${t.total_ms} ms sampled. Inclusive by file:`);
    for (const x of t.incl_by_file.slice(0, 25)) console.log(`    ${String(x.ms).padStart(7)}  ${x.name}`);
    console.log(`  ${name}: self by function:`);
    for (const x of t.self_by_fn.slice(0, 25)) console.log(`    ${String(x.ms).padStart(7)}  ${x.name}`);
  }
  await ctx.close();
}
await browser.close();
fs.writeFileSync(path.join(out, "summary.json"), JSON.stringify(results, null, 1));
const md = results.map((r) => `| ${r.slug || "(start)"} | ${r.dom_ms} | ${r.ready_ms ?? "timeout"} | ${Object.entries(r.targets).map(([n, t]) => `${n} ${t.total_ms ?? "?"}`).join(", ")} |`);
fs.writeFileSync(path.join(out, "summary.md"), `| slide | DOM ms | drawn ms | sampled ms |\n|---|---|---|---|\n${md.join("\n")}\n`);
console.log("\n" + fs.readFileSync(path.join(out, "summary.md"), "utf8"));
