// Runs the scaling check: node run.js SCALING_BUNDLE [FAMILY...]
// With families named, it checks only those and prints every count.
// See docs/performance.md, "Scaling benchmarks".
//
// Each family gets a process of its own. The memo tables are global, so in one
// process a family's counts would depend on the families before it.

"use strict";
const { execFile } = require("node:child_process");
const { availableParallelism } = require("node:os");
const { join } = require("node:path");

const [bundle, ...named] = process.argv.slice(2);

function scaling(...args) {
  const flags = ["--stack-size=8192", "-r", join(__dirname, "count_work.js")];
  return new Promise((resolve) => {
    execFile(
      process.execPath,
      [...flags, bundle, ...args],
      { maxBuffer: 1 << 26 },
      (error, stdout, stderr) =>
        // A signal or a failed start leaves no other trace.
        resolve({
          ok: !error,
          output:
            stdout + stderr || (error ? `${args.join(" ")}: ${error}\n` : ""),
        }),
    );
  });
}

async function main() {
  // Also checks the counter itself, and the cache hit on a caret move.
  const list = await scaling("--list");
  if (!list.ok) {
    console.log(`Scaling check FAILED before any family ran:\n${list.output}`);
    return 1;
  }
  const families = named.length ? named : list.output.trim().split("\n");
  const results = new Array(families.length);
  let next = 0;
  // Not one per core: the budgets run alongside (`dune build @test-perf`).
  const workers = Math.min(3, availableParallelism());
  await Promise.all(
    Array.from({ length: workers }, async () => {
      while (next < families.length) {
        const i = next++;
        results[i] = await scaling(
          ...(named.length ? ["--verbose"] : []),
          families[i],
        );
      }
    }),
  );
  const failed = results.filter((r) => !r.ok).length;
  if (failed) {
    console.log(
      `Scaling check FAILED for ${failed} of ${families.length} families.` +
        ' See docs/performance.md, "Scaling benchmarks".',
    );
  } else {
    console.log(`Scaling check: ${families.length} families within limits.`);
  }
  process.stdout.write(results.map((r) => r.output).join(""));
  return failed ? 1 : 0;
}

main().then((code) => {
  process.exitCode = code;
});
