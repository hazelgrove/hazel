// How deep a program each part of Hazel takes in the browser
// (docs/performance.md, "Depth"):
//
//   node run.js [--out FILE] [--port N] [--families a,b] [--parts a,b]
//
// from the root of the checkout, once depth_page.bc.js and depth_worker.bc.js
// are built. Prints a table: for each part, the deepest program it took.
"use strict";
const { execFile } = require("child_process");
const { mkdirSync, mkdtempSync, readFileSync, writeFileSync } = require("fs");
const http = require("http");
const { tmpdir } = require("os");
const { join } = require("path");
const { launch } = require("./chromium.js");

const option = (name, otherwise) => {
  const at = process.argv.indexOf(`--${name}`);
  return at < 0 ? otherwise : process.argv[at + 1];
};

const bundles = "_build/default/bench/depth";
const parts = {
  page: ["parse", "make term", "statics + elaboration", "syntax cache", "draw",
    "save", "fast_equal", "annotation_trace", "eval info", "encode request",
    "decode response", "collect stream", "print result", "print program"],
  worker: ["decode request", "evaluate", "reuse pass", "encode response"],
};
// The largest depth tried. Preparing a program of depth n takes time that grows
// as n^2 for some.
const largest =
  { let: 8000, parens: 4000, plus: 4000, cons: 4000, fun: 2000, case: 1000 };
const smallest = 62.5;

const tabs = Number(option("tabs", "8"));       // trials at once
const patience = 30_000; // ms for one trial
const preparing = 4;  // programs prepared at once: 2 GB for the largest

const only = (name, all) => option(name, all.join(",")).split(",");
const families = only("families", Object.keys(largest));
const chosen = only("parts", [...parts.page, ...parts.worker]);

// At most n of the functions given to it at a time.
const limit = n => {
  let free = n;
  const queue = [];
  const next = () => {
    if (free === 0 || queue.length === 0) return;
    free -= 1;
    const { run, resolve, reject } = queue.shift();
    run().then(resolve, reject).finally(() => { free += 1; next(); });
  };
  return run => new Promise((resolve, reject) => {
    queue.push({ run, resolve, reject });
    next();
  });
};

const dir = mkdtempSync(join(tmpdir(), "hazel-depth-"));
const prepareLimit = limit(preparing);
const prepared = new Map();
// Writes the inputs of every part for the program. The stack of node is as
// large as this shell may make it.
const prepare = (family, n) => {
  const name = `${family}-${n}`;
  if (!prepared.has(name)) {
    mkdirSync(join(dir, name));
    const command = `ulimit -s unlimited; exec node --stack-size=900000 \
      --require ./test/idb_stub.js ${bundles}/depth_page.bc.js \
      ${family} ${n} ${join(dir, name)}`;
    prepared.set(name, prepareLimit(() => new Promise((resolve, reject) =>
      execFile("bash", ["-c", command], { maxBuffer: 1 << 28 },
        (error, _, stderr) => error
          ? reject(new Error(`${name}: ${stderr.slice(-2000)}`)) : resolve()))));
  }
  return prepared.get(name);
};

const files = {
  "/": () => "<!doctype html><body></body>",
  "/page.html": () => "<!doctype html><body><script src=page.js></script></body>",
  "/page.js": () => readFileSync(`${bundles}/depth_page.bc.js`),
  "/worker.js": () => readFileSync(`${bundles}/depth_worker.bc.js`) + `
    onmessage = ({ data: [part, input] }) => postMessage(depthRun(part, input));`,
};
const server = http.createServer((request, response) => {
  const path = decodeURIComponent(request.url);
  const type = path.endsWith(".js") ? "text/javascript" : "text/html";
  try {
    const body = path.startsWith("/input/")
      ? readFileSync(join(dir, path.slice(7))) : files[path]();
    response.writeHead(200, { "content-type": type });
    response.end(body);
  } catch {
    response.writeHead(404);
    response.end();
  }
});

// Runs in the tab: one part on one input, in a page or worker of its own, as
// code that has run before is compiled to smaller frames.
const trial = async (place, part, name) => {
  const input =
    await (await fetch(encodeURI(`/input/${name}/${part}`))).arrayBuffer();
  if (place === "worker") {
    const worker = new Worker("/worker.js");
    const result = await new Promise(resolve => {
      worker.onmessage = ({ data }) => resolve(data);
      worker.onerror = ({ message }) => resolve(`raised ${message}`);
      worker.postMessage([part, input]);
    });
    worker.terminate();
    return result;
  }
  const frame = document.createElement("iframe");
  frame.src = "/page.html";
  const loaded = new Promise(resolve => { frame.onload = resolve; });
  document.body.append(frame);
  await loaded;
  try {
    // From a task of its own, as an event would
    return await new Promise((resolve, reject) => frame.contentWindow.setTimeout(
      () => { try { resolve(frame.contentWindow.depthRun(part, input)); }
        catch (error) { resolve(`raised ${error}`); } }, 0));
  } finally {
    frame.remove();
  }
};

async function main() {
  const port = Number(option("port",
    (process.env.STEVEDORE_PORTS || "0").split("-")[0]));
  await new Promise(resolve => server.listen(port, "127.0.0.1", resolve));
  const url = `http://127.0.0.1:${server.address().port}/`;
  const browser = await launch();
  const pool = await Promise.all(Array.from({ length: tabs }, () => browser.open(url)));
  const tabLimit = limit(tabs);
  const failures = new Set();
  const takes = async (place, part, family, n) => {
    await prepare(family, n);
    const result = await tabLimit(async () => {
      const tab = pool.pop();
      try {
        const begun = Date.now();
        const result = await Promise.race([
          tab.run(`(${trial})(${JSON.stringify(place)},
            ${JSON.stringify(part)}, "${family}-${n}")`),
          new Promise(resolve => setTimeout(resolve, patience, "too slow")),
        ]);
        console.error(`${part}, ${family} ${n}: ${result}, ${Date.now() - begun} ms`);
        return result;
      } finally {
        pool.push(tab);
      }
    });
    if (result !== "ok" && result !== "stack overflow") {
      failures.add(`${part}, ${family} ${n}: ${result}`);
    }
    return result === "ok";
  };
  // The deepest program taken, to within a fifth: doubling, then the sizes
  // between the last that passed and the first that did not.
  const measure = async (place, part, family) => {
    const top = largest[family];
    const size = quarter => Math.min(top, Math.round(smallest * 2 ** (quarter / 4)));
    let low = -4;
    let high = null;
    for (let at = 0; high === null; at += 4) {
      if (await takes(place, part, family, size(at))) {
        low = at;
        if (size(at) === top) return `>${top}`;
      } else {
        high = at;
      }
    }
    if (low < 0) return `<${size(0)}`;
    while (high - low > 1) {
      const middle = (low + high) >> 1;
      if (await takes(place, part, family, size(middle))) low = middle;
      else high = middle;
    }
    return String(size(low));
  };
  const rows = await Promise.all(Object.entries(parts).flatMap(([place, names]) =>
    names.filter(part => chosen.includes(part)).map(async part =>
      [part, place, ...await Promise.all(
        families.map(family => measure(place, part, family)))])));
  const table = [
    `| part | runs in | ${families.join(" | ")} |`,
    `|---|---|${families.map(() => "--:|").join("")}`,
    ...rows.map(row => `| ${row.join(" | ")} |`),
  ].join("\n") + "\n";
  process.stdout.write(table);
  if (option("out")) writeFileSync(option("out"), table);
  if (failures.size > 0) {
    console.log(`Not a stack overflow:\n${[...failures].join("\n")}`);
  }
  browser.close();
  server.close();
}

main().then(() => process.exit(0), error => { console.error(error); process.exit(1); });
