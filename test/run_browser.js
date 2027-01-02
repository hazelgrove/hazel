// Shared browser-test helpers (Chromium launch, platform shortcut modifier)
// and runner for `make test-browser`: serves the release build on a free
// loopback port and runs the selected browser suites.
"use strict";
const { spawn } = require("node:child_process");
const fs = require("node:fs");
const http = require("node:http");
const path = require("node:path");
const { chromium } = require("playwright-core");

// Cmd on macOS, Ctrl elsewhere. Tests that intentionally send Ctrl on every
// platform (e.g., Ctrl+click or Emacs line navigation) pass "Control+..." directly.
const primaryModifier = process.platform === "darwin" ? "Meta" : "Control";
const shortcut = key => primaryModifier + "+" + key;

function launchBrowser() {
  return chromium.launch(
    process.env.CHROMIUM ? {executablePath: process.env.CHROMIUM} : {}
  );
}

const frames = page => page.evaluate(() => new Promise(resolve =>
  requestAnimationFrame(() => requestAnimationFrame(() => resolve()))));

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
    server.listen(Number(process.env.STEVEDORE_PORTS?.split("-")[0] || 0), "127.0.0.1", () => {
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

function selectSuites(args, url) {
  const layoutParts = new Set(require("./layout_browser.js").PARTS.map(p => p.name));
  const foldParts = new Set(require("./fold_browser.js").PARTS.map(p => p.name));
  const random = {name: "test/browser_steps.js", path: path.join(__dirname, "browser_steps.js"), args: [url]};
  if (args.includes("--list")) {
    console.log([...layoutParts, ...foldParts, "random"].join("\n"));
    return null;
  }
  if (!args.length) {
    return [
      {name: "test/layout_browser.js", path: path.join(__dirname, "layout_browser.js"), args: [url]},
      {name: "test/fold_browser.js", path: path.join(__dirname, "fold_browser.js"), args: []},
      random,
    ];
  }
  const unknown = args.filter(a => a !== "random" && !layoutParts.has(a) && !foldParts.has(a));
  if (unknown.length) {
    throw new Error("Unknown part(s): " + unknown.join(", ") +
      ". Available: " + [...layoutParts, ...foldParts, "random"].join(", "));
  }
  const suites = [];
  const chosenLayout = args.filter(a => layoutParts.has(a));
  const chosenFold = args.filter(a => foldParts.has(a));
  if (chosenLayout.length) {
    suites.push({
      name: "test/layout_browser.js",
      path: path.join(__dirname, "layout_browser.js"),
      args: [url, ...chosenLayout],
    });
  }
  if (chosenFold.length) {
    suites.push({
      name: "test/fold_browser.js",
      path: path.join(__dirname, "fold_browser.js"),
      args: chosenFold,
    });
  }
  if (args.includes("random")) suites.push(random);
  return suites;
}

async function main() {
  const args = process.argv.slice(2);
  if (args.includes("--list")) {
    selectSuites(args, "");
    return;
  }
  const wwwDir = process.env.HAZEL_WWW_DIR ||
    path.resolve(__dirname, "../_build/default/src/web/www");
  const server = await serveDir(wwwDir);
  const stop = () => {
    if (activeChild) activeChild.kill("SIGTERM");
    server.close().finally(() => process.exit(130));
  };
  process.once("SIGINT", stop);
  process.once("SIGTERM", stop);
  const failed = [];
  try {
    const suites = selectSuites(args, server.url);
    for (const suite of suites) {
      console.log("=== " + suite.name + " ===");
      const code = await runScript(suite.path, suite.args);
      if (code !== 0) failed.push(suite.name);
    }
  } finally {
    process.removeListener("SIGINT", stop);
    process.removeListener("SIGTERM", stop);
    await server.close();
  }
  if (failed.length) {
    console.error("\nBrowser test suite failures: " + failed.join(", "));
    process.exitCode = 1;
  }
}

module.exports = { launchBrowser, serveDir, shortcut, primaryModifier, frames, selectParts };

if (require.main === module) {
  main().catch(e => { console.error(e); process.exitCode = 1; });
}
