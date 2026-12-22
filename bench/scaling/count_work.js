// Preloaded by node (-r) ahead of scaling.bc.js: defines countWork(run), the
// work `run` does. See docs/performance.md, "Scaling benchmarks".
//
// Work is V8's precise block coverage, summed over the bundle: how many times
// each function was entered and each loop body, branch and continuation ran.
// Function entries alone (perf_work.re's editor_calls) are not enough here:
// js_of_ocaml compiles a self tail call to a loop, so a quadratic walk down a
// list can be a single entry. V8 only instruments blocks in functions compiled
// after coverage starts, so this has to run before the bundle loads.

"use strict";
const { Session } = require("node:inspector");
const { setFlagsFromString } = require("node:v8");
const { resolve } = require("node:path");
const { pathToFileURL } = require("node:url");

// Ids end in bits drawn once per process, and polymorphic hashes of syntax see
// them: a random seed moves the counts by about 1%. Pin the source that
// js_of_ocaml's caml_sys_random_seed reads.
Object.defineProperty(globalThis.crypto, "getRandomValues", {
  value: (array) => array.fill(2771),
});

// Counts have to be exact. V8 loses a function's counts when an optimizing
// compiler takes it over, or when its bytecode is dropped after a few idle
// garbage collections, and both depend on timing: turn them off.
for (const flag of ["--no-opt", "--no-maglev", "--no-flush-bytecode"]) {
  setFlagsFromString(flag);
}

const session = new Session();
session.connect();
// Commands to a session on its own thread complete synchronously.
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

const bundle = pathToFileURL(resolve(process.argv[1])).href;
globalThis.countWork = (run) => {
  post("takePreciseCoverage"); // resets the counts
  run();
  const { result } = post("takePreciseCoverage");
  const script = result.find((s) => s.url === bundle);
  if (!script) throw new Error(`No coverage for ${bundle}`);
  let work = 0;
  for (const f of script.functions) for (const r of f.ranges) work += r.count;
  return work;
};
