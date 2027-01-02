// Shared browser-test helpers (Chromium launch, platform shortcut modifier)
// and runner for `make test-browser`: serves the release build on a free
// loopback port and runs test/layout_browser.js and test/fold_browser.js.
"use strict";
const { spawn } = require("node:child_process");
const fs = require("node:fs");
const http = require("node:http");
const path = require("node:path");

// Cmd on macOS, Ctrl elsewhere. Tests that intentionally send Ctrl on every
// platform (e.g., Ctrl+click or Emacs line navigation) pass "Control+..." directly.
const primaryModifier = process.platform === "darwin" ? "Meta" : "Control";
const shortcut = key => primaryModifier + "+" + key;

function missingBrowserError(message) {
  const err = new Error("Browser tests not run: " + message);
  err.code = "BROWSER_MISSING";
  return err;
}

// Loaded lazily so offline unit tests can require this module without node_modules.
function loadPlaywright(requireFn = require) {
  try {
    return requireFn("playwright-core");
  } catch (e) {
    if (e && e.code === "MODULE_NOT_FOUND") {
      throw missingBrowserError("playwright-core is not installed (run `npm ci` first).");
    }
    throw e;
  }
}

function findBrowser({ env = process.env, existsSync = fs.existsSync, load = loadPlaywright } = {}) {
  if (env.CHROMIUM) {
    if (!existsSync(env.CHROMIUM)) {
      throw missingBrowserError(
        "Chromium executable not found at " + env.CHROMIUM + " (from CHROMIUM)."
      );
    }
    load();
    return env.CHROMIUM;
  }
  const { chromium } = load();
  const executablePath = chromium.executablePath();
  if (!executablePath || !existsSync(executablePath)) {
    throw missingBrowserError(
      "Chromium is not installed" +
      (executablePath ? " at " + executablePath : "") +
      " (set CHROMIUM or run `npx playwright-core install chromium`)."
    );
  }
  return executablePath;
}

function launchBrowser() {
  const executablePath = findBrowser();
  const { chromium } = loadPlaywright();
  return chromium.launch({ executablePath });
}

function selectParts(parts, names) {
  if (!names.length) return parts;
  const byName = new Map(parts.map(p => [p.name, p]));
  const unknown = names.filter(n => !byName.has(n));
  if (unknown.length) {
    throw new Error("Unknown part(s): " + unknown.join(", ") +
      ". Available: " + parts.map(p => p.name).join(", "));
  }
  return names.map(n => byName.get(n));
}

async function runParts(parts, runOne, { prefix = "", log = console.log, error = console.error } = {}) {
  const failures = [];
  for (const part of parts) {
    try {
      await runOne(part);
      log("PASS", prefix + part.name);
    } catch (e) {
      const message = e && e.message ? e.message : String(e);
      failures.push({name: prefix + part.name, message});
      error("FAIL", prefix + part.name + ":", message);
    }
  }
  return failures;
}

function reportFailures(
  failures,
  { error = console.error, onFail = () => { process.exitCode = 1; } } = {}
) {
  if (!failures.length) return false;
  error("\nFailed (" + failures.length + "):");
  for (const f of failures) error("  - " + f.name + ": " + f.message);
  onFail();
  return true;
}

function handleMainError(e, { error = console.error, setExitCode = code => { process.exitCode = code; } } = {}) {
  if (e && e.code === "BROWSER_MISSING") {
    error(e.message);
    setExitCode(2);
    return;
  }
  error(e);
  setExitCode(1);
}

const MIME = {
  ".html": "text/html; charset=utf-8",
  ".js": "application/javascript; charset=utf-8",
  ".mjs": "application/javascript; charset=utf-8",
  ".css": "text/css; charset=utf-8",
  ".json": "application/json; charset=utf-8",
  ".svg": "image/svg+xml",
  ".png": "image/png",
  ".gif": "image/gif",
  ".ico": "image/x-icon",
  ".woff": "font/woff",
  ".woff2": "font/woff2",
  ".ttf": "font/ttf",
  ".mp4": "video/mp4",
  ".wasm": "application/wasm",
  ".md": "text/markdown; charset=utf-8",
  ".txt": "text/plain; charset=utf-8",
};

function serveDir(dir) {
  const root = path.resolve(dir);
  for (const required of ["index.html", "hazel.js", "worker.js", "bundled.js"]) {
    const target = path.join(root, required);
    if (!fs.existsSync(target)) {
      throw new Error(
        "Missing release build artifact: " + target +
        ". Build with `dune build src --profile release` first."
      );
    }
  }
  const server = http.createServer((req, res) => {
    if (req.method !== "GET" && req.method !== "HEAD") {
      res.writeHead(405);
      res.end();
      return;
    }
    let pathname;
    try {
      pathname = decodeURIComponent(new URL(req.url, "http://127.0.0.1").pathname);
    } catch {
      res.writeHead(400);
      res.end();
      return;
    }
    let filePath = path.resolve(root, "." + pathname);
    if (filePath !== root && !filePath.startsWith(root + path.sep)) {
      res.writeHead(403);
      res.end();
      return;
    }
    let stat;
    try {
      stat = fs.statSync(filePath);
      if (stat.isDirectory()) {
        filePath = path.join(filePath, "index.html");
        stat = fs.statSync(filePath);
      }
    } catch {
      res.writeHead(404);
      res.end();
      return;
    }
    const type = MIME[path.extname(filePath).toLowerCase()] || "application/octet-stream";
    res.writeHead(200, {"Content-Type": type, "Content-Length": stat.size});
    if (req.method === "HEAD") {
      res.end();
      return;
    }
    const stream = fs.createReadStream(filePath);
    stream.on("error", () => {
      if (!res.headersSent) res.writeHead(500);
      res.end();
    });
    stream.pipe(res);
  });
  return new Promise((resolve, reject) => {
    server.once("error", reject);
    server.listen(0, "127.0.0.1", () => {
      const { port } = server.address();
      resolve({
        server,
        url: "http://127.0.0.1:" + port + "/",
        close: () => new Promise(done => {
          server.closeAllConnections?.();
          server.close(() => done());
        }),
      });
    });
  });
}

let activeChild = null;

function runScript(scriptPath, args) {
  return new Promise((resolve, reject) => {
    const child = spawn(process.execPath, [scriptPath, ...args], {stdio: "inherit"});
    activeChild = child;
    child.once("error", err => {
      activeChild = null;
      reject(err);
    });
    child.once("exit", (code, signal) => {
      activeChild = null;
      resolve(signal ? 1 : (code ?? 1));
    });
  });
}

function selectSuites(args, {
  layoutParts = require("./layout_browser.js").PARTS,
  foldParts = require("./fold_browser.js").PARTS,
  log = console.log,
} = {}) {
  const layoutNames = new Set(layoutParts.map(p => p.name));
  const foldNames = new Set(foldParts.map(p => p.name));
  if (args.includes("--list")) {
    log([...layoutNames, ...foldNames].join("\n"));
    return null;
  }
  if (!args.length) {
    return [
      {name: "test/layout_browser.js", path: path.join(__dirname, "layout_browser.js"), needsServer: true, args: []},
      {name: "test/fold_browser.js", path: path.join(__dirname, "fold_browser.js"), needsServer: false, args: []},
    ];
  }
  const unknown = args.filter(a => !layoutNames.has(a) && !foldNames.has(a));
  if (unknown.length) {
    throw new Error("Unknown part(s): " + unknown.join(", ") +
      ". Available: " + [...layoutNames, ...foldNames].join(", "));
  }
  const suites = [];
  const chosenLayout = args.filter(a => layoutNames.has(a));
  const chosenFold = args.filter(a => foldNames.has(a));
  if (chosenLayout.length) {
    suites.push({
      name: "test/layout_browser.js",
      path: path.join(__dirname, "layout_browser.js"),
      needsServer: true,
      args: chosenLayout,
    });
  }
  if (chosenFold.length) {
    suites.push({
      name: "test/fold_browser.js",
      path: path.join(__dirname, "fold_browser.js"),
      needsServer: false,
      args: chosenFold,
    });
  }
  return suites;
}

async function main() {
  const args = process.argv.slice(2);
  const suites = selectSuites(args);
  if (!suites) return;
  findBrowser();
  const wwwDir = process.env.HAZEL_WWW_DIR ||
    path.resolve(__dirname, "../_build/default/src/web/www");
  const server = suites.some(s => s.needsServer) ? await serveDir(wwwDir) : null;
  const stop = () => {
    if (activeChild) activeChild.kill("SIGTERM");
    Promise.resolve(server?.close()).finally(() => process.exit(130));
  };
  process.once("SIGINT", stop);
  process.once("SIGTERM", stop);
  const failed = [];
  try {
    for (const suite of suites) {
      console.log("=== " + suite.name + " ===");
      const suiteArgs = suite.needsServer ? [server.url, ...suite.args] : suite.args;
      const code = await runScript(suite.path, suiteArgs);
      if (code !== 0) failed.push(suite.name);
    }
  } finally {
    process.removeListener("SIGINT", stop);
    process.removeListener("SIGTERM", stop);
    if (server) await server.close();
  }
  if (failed.length) {
    console.error("\nBrowser test suite failures: " + failed.join(", "));
    process.exitCode = 1;
  }
}

module.exports = {
  findBrowser,
  handleMainError,
  launchBrowser,
  loadPlaywright,
  reportFailures,
  runParts,
  selectParts,
  selectSuites,
  serveDir,
  shortcut,
};

if (require.main === module) {
  main().catch(handleMainError);
}
