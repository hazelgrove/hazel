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

// Compare the very same edit in fresh processes. The first count warms
// the checker. The others each count statics for one key.
const edits = [
  ["let", 500, "first"],
  ["let", 500, "last"],
  ["module", 400, "first"],
  ["module", 400, "last"],
  ["function", 500, "first"],
  ...["inferred", "written", "members", "signed"].flatMap((shape) =>
    ["first", "last"].map((side) => [shape, 500, side])),
  ["name", 500, "first"],
];

function checkEdit(edit, whole, reuse) {
  const counts = (r) =>
    r.output.trim().split("\n").map((line) => line.split(" ").map(Number));
  const [[baseCold, baseline], ...base] = counts(whole);
  const [[cold, initial], ...work] = counts(reuse);
  const name = edit.join(" ");
  const keys = ["insert 2", "insert 3", "delete 3"];
  if (
    !whole.ok || !reuse.ok ||
    base.length !== keys.length || work.length !== keys.length ||
    [baseCold, cold, baseline, initial].some((n) => !Number.isSafeInteger(n) || n <= 0) ||
    [...base, ...work].some(([blocks, calls, ...rest]) =>
      rest.length || !Number.isSafeInteger(blocks) || blocks <= 0 ||
      !Number.isSafeInteger(calls) || calls < 0)
  ) {
    return { ok: false, output: name + "\n" + whole.output + reuse.output };
  }
  // A permanently disabled cache would satisfy the upper bound alone.
  const [shape, size, side] = edit;
  const container = ["members", "signed", "module"].includes(shape) ? 1 : 0;
  // Only changing the first integer binding invalidates its whole suffix.
  const one = side === "last" || (shape !== "let" && shape !== "module");
  const budget = ([blocks, calls], i) => {
    const [fresh, all] = base[i];
    return baseline === size + container && all === baseline && initial === all &&
      100 * blocks <= 105 * fresh &&
      (!one || blocks < fresh) &&
      (i === 2 ? calls === 0 : one ? calls === 1 + container : calls > 0);
  };
  return {
    ok: work.every(budget),
    output:
      name + ` (cold ${cold} vs ${baseCold})\n` +
      work.map((n, i) =>
        `  ${budget(n, i) ? "OK" : "FAILED"} ${keys[i]}: ${n[0]} blocks vs ${base[i][0]} whole, ` +
        `${n[1]} bindings vs ${base[i][1]} whole\n`
      ).join(""),
  };
}

async function main() {
  // Also checks the counter itself, and the cache hit on a caret move.
  const list = await scaling("--list");
  if (!list.ok) {
    console.log(`Scaling check FAILED before any family ran:\n${list.output}`);
    return 1;
  }
  const keys = !named.length || named.includes("--keys");
  const families = named.length
    ? named.filter((name) => name !== "--keys")
    : list.output.trim().split("\n");
  const jobs = families.map((name) => [...(named.length ? ["--verbose"] : []), name]);
  if (keys) {
    for (const edit of edits) {
      jobs.push(["--key", "whole", ...edit], ["--key", "reuse", ...edit]);
    }
  }
  const results = new Array(jobs.length);
  let next = 0;
  // Not one per core: the budgets run alongside (`dune build @test-perf`).
  const workers = Math.min(3, availableParallelism());
  await Promise.all(
    Array.from({ length: workers }, async () => {
      while (next < jobs.length) {
        const i = next++;
        results[i] = await scaling(...jobs[i]);
      }
    }),
  );
  if (keys) {
    const totals = results.splice(families.length);
    edits.forEach((edit, i) => {
      results.push(checkEdit(edit, totals[2 * i], totals[2 * i + 1]));
    });
  }
  const failed = results.filter((r) => !r.ok).length;
  if (failed) {
    console.log(
      `Scaling check FAILED for ${failed} of ${results.length} checks.` +
        ' See docs/performance.md, "Scaling benchmarks".',
    );
  } else {
    console.log(`Scaling check: ${results.length} checks within limits.`);
  }
  process.stdout.write(results.map((r) => r.output).join(""));
  return failed ? 1 : 0;
}

main().then((code) => {
  process.exitCode = code;
});
