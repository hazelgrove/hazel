// Temporary (livelits merge): count_work.js, plus a per-function breakdown of
// the largest measurement, printed at exit, to compare two builds.
"use strict";
const { realpathSync } = require("node:fs");
const { Session } = require("node:inspector");
const { setFlagsFromString } = require("node:v8");
const { pathToFileURL } = require("node:url");
Object.defineProperty(globalThis.crypto, "getRandomValues", {
  value: (array) => array.fill(2771),
});
for (const flag of ["--no-opt", "--no-maglev", "--no-flush-bytecode"]) {
  setFlagsFromString(flag);
}
const session = new Session();
session.connect();
function post(method, params = {}) {
  let reply;
  session.post(`Profiler.${method}`, params, (error, data) => {
    reply = { error, data };
  });
  if (!reply || reply.error) throw new Error(`Inspector failed: ${method}`);
  return reply.data;
}
post("enable");
post("startPreciseCoverage", { callCount: true, detailed: true });
const bundle = pathToFileURL(realpathSync(process.argv[1])).href;
let snaps = [];
globalThis.takeWork = () => {
  const { result } = post("takePreciseCoverage");
  const script = result.find((s) => s.url === bundle);
  if (!script) throw new Error(`No coverage for ${bundle}`);
  let work = 0;
  const fns = new Map();
  for (const f of script.functions) {
    let w = 0;
    for (const r of f.ranges) w += r.count;
    work += w;
    if (w > 0) {
      const key = `${f.functionName || "?"}@${f.ranges[0].startOffset}`;
      fns.set(key, (fns.get(key) || 0) + w);
    }
  }
  snaps.push({ work, fns });
  return work;
};
process.on("exit", () => {
  // The last count is the edit at the largest size; 8 counts earlier, the
  // edit at the size before (see bench/scaling/scaling.re, measure).
  for (const [label, i] of [["EDIT_LAST", snaps.length - 1], ["EDIT_PREV", snaps.length - 9]]) {
    const snap = snaps[i];
    if (!snap) continue;
    const rows = [...snap.fns.entries()].sort((a, b) => b[1] - a[1]).slice(0, 150);
    process.stderr.write(`${label} ${snap.work}\n`);
    for (const [k, v] of rows) process.stderr.write(`${label}\t${v}\t${k}\n`);
  }
});
