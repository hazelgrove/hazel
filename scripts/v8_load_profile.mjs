// A slide's load by V8's own sampling log (^ticket(1006)), for slides whose main thread stays busy after they draw,
// so that the DevTools profiler cannot be stopped (the foreign game slides). Chrome runs with --js-flags=--prof, a
// fresh browser per slide; the log is written by V8's profiler thread whatever the page is doing. After the slide
// draws and AFTER_MS more, the browser is closed and each isolate's log is read with node --prof-process --preprocess.
// Each tick is named by the innermost OCaml source line that --debuginfo tags near its JavaScript, and split by phase,
// in two windows: the load (until drawn) and after the draw.
//
//   node scripts/v8_load_profile.mjs http://localhost:8111 _build/default/src/web/www out-dir slug [slug ...]
import fs from "node:fs";
import path from "node:path";
import { execFileSync } from "node:child_process";
import puppeteer from "puppeteer-core";

const [base, www, out, ...slugs] = process.argv.slice(2);
const AFTER_MS = +(process.env.AFTER_MS || 15000);
fs.mkdirSync(out, { recursive: true });

// --debuginfo tags, by script and line
const tags = {};
for (const f of ["hazel.js", "worker.js"]) {
  const p = path.join(www, f);
  if (!fs.existsSync(p)) continue;
  const lines = fs.readFileSync(p, "utf8").split("\n"), tag = /\/\*<<([^:>]+):(\d+):\d+>>\*\/|\/\/# (\d+) "([^"]+)"/g;
  tags[f] = lines.map((l) => { let x, last = null; tag.lastIndex = 0; while ((x = tag.exec(l))) last = x[1] ? [x[1], +x[2]] : [x[4], +x[3]]; return last; });
  console.log(`${f}: ${tags[f].filter(Boolean).length} lines tagged`);
}
const PHASES = [
  ["hazel-jit compile", /language\/dynamics\/HazelJit(Compile)?\.re$|HazelJitValue\.re$/],
  ["hazel-jit compiled code", /^hazel-jit-\d+\.js$/],
  ["hazel-jit run", /HazelJitRun\.re$/],
  ["livelit", /LivelitProj\.re$|UserLivelit\.re$|MvuShape\.re$/],
  ["elaboration", /Elaborator\.re$/],
  ["evaluation", /language\/dynamics\//],
  ["statics", /language\/statics\/|CachedStatics\.re$|DefStatics\.re$/],
  ["parse", /FastParse\.re$|Parser\.re$|MakeTerm\.re$|haz3lcore\/lang\/|menhir|PersistentZipper\.re$/],
  ["persistence", /HazelDB\.re$|ezjs_idb|ScratchPersist\.re$|ShareCodec\.re$|marshal/],
  ["view", /virtual_?dom|ProjectorView\.re$|Code\w*\.re$|CellEditor\.re$|\/view\//],
];
const phaseOf = (file) => { for (const [n, re] of PHASES) if (re.test(file)) return n; return null; };
// a code entry's name: "funcName https://host/hazel.js:LINE:COL" (V8's own naming)
const memo = new Map();
const where = (name) => {
  if (memo.has(name)) return memo.get(name);
  let r = { file: "(native)", fn: name.slice(0, 80) };
  const m = name.match(/^(.*?)\s*(\S+?):(\d+):(\d+)$/);
  if (m) {
    const url = m[2], file = url.split("/").pop().split("?")[0], line = +m[3] - 1;
    r = { file, fn: m[1] || "(anonymous)" };
    const t = tags[file];
    if (t) {
      let hit = null;
      for (let i = line; i < Math.min(t.length, line + 6) && !hit; i++) hit = t[i];
      for (let i = line - 1; i >= 0 && !hit && i > line - 200; i--) hit = t[i];
      if (hit) r = { file: hit[0].replace(/^.*?\/(src\/)/, "$1"), fn: `${m[1] || "?"}:${hit[1]}` };
    }
  }
  memo.set(name, r);
  return r;
};
const VM = ["js", "gc", "parser", "bytecode compiler", "compiler", "other", "external", "atomics wait", "idle", "logging"];

const summarizeCounts = (list) => {
  const by = {};
  for (const e of list) {
    const k = by[e.kind] || (by[e.kind] = { n: 0, ms: 0, big: [], hashes: {} });
    k.n++; k.ms += e.ms;
    if (e.ms >= 20) k.big.push({ t: Math.round(e.t), ms: Math.round(e.ms), size: e.size, hash: e.hash });
    k.hashes[e.hash] = (k.hashes[e.hash] || 0) + 1;
  }
  for (const k of Object.values(by)) { k.ms = Math.round(k.ms); k.repeats = Object.values(k.hashes).filter((x) => x > 1).length; k.distinct = Object.keys(k.hashes).length; delete k.hashes; }
  return by;
};
const results = [];
for (const slug of slugs) {
  const dir = path.join(out, slug);
  fs.mkdirSync(dir, { recursive: true });
  const browser = await puppeteer.launch({
    executablePath: process.env.CHROME || "/usr/bin/google-chrome", headless: true,
    args: ["--no-sandbox", "--window-size=1600,1000", `--js-flags=${process.env.STACK_KB ? `--stack-size=${process.env.STACK_KB} ` : ""}--prof --logfile=${dir}/v8.log`],
    protocolTimeout: 60000,
  });
  const page = await browser.newPage();
  await page.setViewport({ width: 1600, height: 1000 });
  const url = `${base}/?slide=${slug}&fresh=1&frames=timer`;
  const t0 = Date.now();
  await page.goto(url, { waitUntil: "domcontentloaded", timeout: 120000 });
  let tReady = null;
  try {
    await page.waitForFunction(() => !document.querySelector(".loading") &&
      document.querySelector(".user-livelit svg, .user-livelit canvas, .user-livelit hazel-canvas, .user-livelit table, .user-livelit button"),
      { polling: 250, timeout: 120000 });
    tReady = Date.now() - t0;
  } catch (e) { console.log(`${slug}: not drawn: ${e.message}`); }
  // (the profile branch's LoadCounts: each type check that missed Statics' cache, each text parse, each term built)
  const counts = async () => page.evaluate(() => (globalThis.hazelLoadCounts || []).map((e) => ({ ...e })));
  let atDraw = null;
  try { atDraw = await Promise.race([counts(), new Promise((_, j) => setTimeout(() => j(new Error("busy")), 20000))]); } catch (e) { console.log(`${slug}: counts at draw: ${e.message}`); }
  await new Promise((r) => setTimeout(r, AFTER_MS));
  let atEnd = null;
  try { atEnd = await Promise.race([counts(), new Promise((_, j) => setTimeout(() => j(new Error("busy")), 20000))]); } catch (e) { console.log(`${slug}: counts at end: ${e.message}`); }
  const tEnd = Date.now() - t0;
  await browser.close().catch(() => {});
  await new Promise((r) => setTimeout(r, 1500));
  // the page's isolate is the log that names hazel.js; a worker's names worker.js
  const logs = fs.readdirSync(dir).filter((f) => f.endsWith(".log")).map((f) => path.join(dir, f));
  const res = { slug, ready_ms: tReady, end_ms: tEnd, isolates: {},
    counts_at_draw: atDraw && summarizeCounts(atDraw), counts_at_end: atEnd && summarizeCounts(atEnd) };
  fs.writeFileSync(path.join(dir, "counts.json"), JSON.stringify({ atDraw, atEnd }));
  for (const log of logs) {
    const txt = fs.readFileSync(log, "utf8");
    const who = txt.includes("/hazel.js:") ? "page" : txt.includes("/worker.js:") ? "worker" : null;
    if (!who || res.isolates[who]) continue;
    let pre;
    // (node prints "Testing v8 version different from logging version" first when Chrome's V8 is newer)
    try { const o = execFileSync(process.execPath, ["--prof-process", "--preprocess", log], { maxBuffer: 1 << 30 }).toString(); pre = JSON.parse(o.slice(o.indexOf("{"))); }
    catch (e) { res.isolates[who] = { error: String(e.message).slice(0, 300) }; continue; }
    const ticks = pre.ticks || [];
    if (!ticks.length) { res.isolates[who] = { error: "no ticks" }; continue; }
    const tm0 = ticks[0].tm;
    // the load window ends at the draw, measured from navigation; the log starts with the isolate, about at navigation
    const cut = tReady == null ? Infinity : tReady * 1000;
    const win = { load: { n: 0, phases: {}, fn: {}, entry: {} }, after: { n: 0, phases: {}, fn: {}, entry: {} } };
    // for a sample in evaluation or GC, the caller in the editor or the app: the first frame, leaf upward, in
    // src/haz3lcore or src/web (with the two frames above it), which says who asked for the evaluation
    const entryOf = (s) => {
      const fr = [];
      for (let i = 0; i < s.length; i += 2) { const c = pre.code[s[i]]; if (c && c.name) fr.push(where(c.name)); }
      const k = fr.findIndex((l) => /^src\/(haz3lcore|web)\//.test(l.file) && !/MvuShape|IdentityMemo/.test(l.file));
      return k < 0 ? null : fr.slice(k, k + 3).map((l) => `${l.file.replace(/^src\//, "")}:${l.fn}`).join(" < ");
    };
    for (const t of ticks) {
      const w = t.tm - tm0 <= cut ? win.load : win.after;
      w.n++;
      let ph = t.vm === 1 ? "gc" : t.vm === 8 ? "idle" : null, leaf = null;
      const s = t.s || [];
      for (let i = 0; i < s.length && !(ph && leaf); i += 2) {
        const c = pre.code[s[i]];
        if (!c || !c.name) continue;
        const l = where(c.name);
        if (!leaf) leaf = `${l.file} ${l.fn}`;
        if (!ph) ph = phaseOf(l.file);
      }
      ph = ph || (VM[t.vm] && t.vm !== 0 ? VM[t.vm] : "other");
      w.phases[ph] = (w.phases[ph] || 0) + 1;
      if (ph === "evaluation" || ph === "gc") { const e = entryOf(s); if (e) w.entry[`${ph}: ${e}`] = (w.entry[`${ph}: ${e}`] || 0) + 1; }
      if (leaf) w.fn[leaf] = (w.fn[leaf] || 0) + 1;
    }
    const top = (o, k) => Object.entries(o).sort((a, b) => b[1] - a[1]).slice(0, k).map(([name, n]) => ({ name, n }));
    res.isolates[who] = { ticks: ticks.length, span_ms: Math.round((ticks.at(-1).tm - tm0) / 1000),
      load: { ticks: win.load.n, phases: top(win.load.phases, 20), fn: top(win.load.fn, 40), entry: top(win.load.entry, 30) },
      after: { ticks: win.after.n, phases: top(win.after.phases, 20), fn: top(win.after.fn, 40) } };
  }
  results.push(res);
  console.log(`\n== ${slug}: drawn ${tReady} ms, closed at ${tEnd} ms`);
  for (const [w, c] of [["at draw", res.counts_at_draw], ["at end", res.counts_at_end]]) {
    if (!c) continue;
    console.log(`  counts ${w}:`);
    for (const [k, v] of Object.entries(c)) {
      console.log(`    ${k}: ${v.n} calls, ${v.ms} ms, ${v.distinct} distinct, ${v.repeats} repeated`);
      for (const b of v.big.slice(0, 25)) console.log(`        at ${b.t} ms: ${b.ms} ms, size ${b.size}, hash ${b.hash}`);
    }
  }
  for (const [who, r] of Object.entries(res.isolates)) {
    if (r.error) { console.log(`  ${who}: ${r.error}`); continue; }
    for (const w of ["load", "after"]) {
      console.log(`  ${who} ${w} (${r[w].ticks} ticks): ${r[w].phases.map((x) => `${x.name} ${x.n}`).join(", ")}`);
      for (const x of r[w].fn.slice(0, 15)) console.log(`      ${String(x.n).padStart(6)}  ${x.name}`);
      if (r[w].entry) { console.log("    who asked (evaluation, gc):"); for (const x of r[w].entry.slice(0, 20)) console.log(`      ${String(x.n).padStart(6)}  ${x.name}`); }
    }
  }
}
fs.writeFileSync(path.join(out, "v8-summary.json"), JSON.stringify(results, null, 1));
