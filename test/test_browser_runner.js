// Offline unit tests for test/run_browser.js (static server, suite/part
// selection, missing-browser reporting, and non-halting failure collection):
//   dune build @test/test-browser-runner
//   node --test test/test_browser_runner.js
// Runs without node_modules or Chromium.
"use strict";

const test = require("node:test");
const assert = require("node:assert/strict");
const { spawnSync } = require("node:child_process");
const fs = require("node:fs");
const http = require("node:http");
const os = require("node:os");
const path = require("node:path");

const {
  findBrowser,
  handleMainError,
  loadPlaywright,
  reportFailures,
  runParts,
  selectParts,
  selectSuites,
  serveDir,
  shortcut,
} = require("./run_browser.js");
const { PARTS: LAYOUT_PARTS } = require("./layout_browser.js");
const { PARTS: FOLD_PARTS } = require("./fold_browser.js");

const RUN_BROWSER = path.join(__dirname, "run_browser.js");
const REQUIRED_ARTIFACTS = ["index.html", "hazel.js", "worker.js", "bundled.js"];

function makeWwwDir(t, { omit = [] } = {}) {
  const dir = fs.mkdtempSync(path.join(os.tmpdir(), "hazel-browser-test-"));
  t.after(() => fs.rmSync(dir, { recursive: true, force: true }));
  const files = {
    "index.html": "<!doctype html><title>Hazel</title>",
    "hazel.js": "console.log('hazel');",
    "worker.js": "self.onmessage = () => {};",
    "bundled.js": "export const ok = true;",
    "app.mjs": "export default 1;",
    "style.css": "body { color: black; }",
    "data.json": '{"a":1}',
    "icon.svg": "<svg></svg>",
    "blob.bin": "rawbytes",
  };
  for (const [name, content] of Object.entries(files)) {
    if (omit.includes(name)) continue;
    fs.writeFileSync(path.join(dir, name), content);
  }
  return dir;
}

// Raw HTTP request so path segments like /../ are sent verbatim without URL
// normalization.
function rawRequest(baseUrl, { method = "GET", reqPath = "/" } = {}) {
  const { hostname, port } = new URL(baseUrl);
  return new Promise((resolve, reject) => {
    const req = http.request({ hostname, port, method, path: reqPath }, res => {
      const chunks = [];
      res.on("data", chunk => chunks.push(chunk));
      res.on("end", () => {
        resolve({
          status: res.statusCode,
          headers: res.headers,
          body: Buffer.concat(chunks).toString("utf8"),
        });
      });
    });
    req.on("error", reject);
    req.end();
  });
}

test("serveDir rejects a directory missing any required release artifact", () => {
  for (const missing of REQUIRED_ARTIFACTS) {
    const dir = fs.mkdtempSync(path.join(os.tmpdir(), "hazel-browser-missing-"));
    try {
      for (const name of REQUIRED_ARTIFACTS) {
        if (name !== missing) fs.writeFileSync(path.join(dir, name), "");
      }
      assert.throws(
        () => serveDir(dir),
        err => {
          assert.match(err.message, /Missing release build artifact/);
          assert.ok(err.message.includes(missing));
          return true;
        }
      );
    } finally {
      fs.rmSync(dir, { recursive: true, force: true });
    }
  }
});

test("serveDir serves files with MIME types, directory index.html, and HEAD", async t => {
  const dir = makeWwwDir(t);
  fs.mkdirSync(path.join(dir, "sub"));
  fs.writeFileSync(path.join(dir, "sub", "index.html"), "<p>sub</p>");
  fs.mkdirSync(path.join(dir, "empty"));
  const srv = await serveDir(dir);
  t.after(() => srv.close());

  assert.match(srv.url, /^http:\/\/127\.0\.0\.1:\d+\/$/);

  const root = await rawRequest(srv.url, { reqPath: "/" });
  assert.equal(root.status, 200);
  assert.equal(root.headers["content-type"], "text/html; charset=utf-8");
  assert.equal(root.body, "<!doctype html><title>Hazel</title>");
  assert.equal(Number(root.headers["content-length"]), Buffer.byteLength(root.body));

  const sub = await rawRequest(srv.url, { reqPath: "/sub" });
  assert.equal(sub.status, 200);
  assert.equal(sub.body, "<p>sub</p>");

  const head = await rawRequest(srv.url, { method: "HEAD", reqPath: "/hazel.js" });
  assert.equal(head.status, 200);
  assert.equal(head.headers["content-type"], "application/javascript; charset=utf-8");
  assert.equal(Number(head.headers["content-length"]), Buffer.byteLength("console.log('hazel');"));
  assert.equal(head.body, "");

  for (const [reqPath, expectedType] of [
    ["/app.mjs", "application/javascript; charset=utf-8"],
    ["/style.css", "text/css; charset=utf-8"],
    ["/data.json", "application/json; charset=utf-8"],
    ["/icon.svg", "image/svg+xml"],
    ["/blob.bin", "application/octet-stream"],
  ]) {
    const res = await rawRequest(srv.url, { reqPath });
    assert.equal(res.status, 200, reqPath);
    assert.equal(res.headers["content-type"], expectedType, reqPath);
  }

  const missingFile = await rawRequest(srv.url, { reqPath: "/does-not-exist.js" });
  assert.equal(missingFile.status, 404);

  const emptyDir = await rawRequest(srv.url, { reqPath: "/empty/" });
  assert.equal(emptyDir.status, 404);
});

test("serveDir rejects bad methods (405), malformed URIs (400), and traversal (403)", async t => {
  const parent = fs.mkdtempSync(path.join(os.tmpdir(), "hazel-browser-parent-"));
  t.after(() => fs.rmSync(parent, { recursive: true, force: true }));
  fs.writeFileSync(path.join(parent, "secret.txt"), "top-secret");
  const dir = path.join(parent, "www");
  fs.mkdirSync(dir);
  for (const name of REQUIRED_ARTIFACTS) fs.writeFileSync(path.join(dir, name), "");

  const srv = await serveDir(dir);
  t.after(() => srv.close());

  for (const method of ["POST", "PUT", "DELETE", "OPTIONS"]) {
    const res = await rawRequest(srv.url, { method, reqPath: "/index.html" });
    assert.equal(res.status, 405, method);
  }

  for (const reqPath of ["/%E0%A4%A", "/%ZZ"]) {
    const res = await rawRequest(srv.url, { reqPath });
    assert.equal(res.status, 400, reqPath);
  }

  // Encoded slashes bypass WHATWG URL dot-segment clamping and hit the 403 guard.
  for (const reqPath of ["/..%2fsecret.txt", "/%2e%2e%2fsecret.txt", "/sub/..%2f..%2fsecret.txt"]) {
    const res = await rawRequest(srv.url, { reqPath });
    assert.equal(res.status, 403, reqPath);
    assert.equal(res.body, "");
  }

  // Unencoded dot-segments are clamped to root by URL parsing and never leak parent files.
  for (const reqPath of ["/../secret.txt", "/%2e%2e/secret.txt"]) {
    const res = await rawRequest(srv.url, { reqPath });
    assert.equal(res.status, 404, reqPath);
    assert.equal(res.body, "");
  }
});

test("selectParts returns all parts, filters in order, and rejects unknown names", () => {
  const parts = [{ name: "alpha" }, { name: "beta" }, { name: "gamma" }];
  assert.equal(selectParts(parts, []), parts);
  assert.deepEqual(
    selectParts(parts, ["gamma", "alpha"]).map(p => p.name),
    ["gamma", "alpha"]
  );
  assert.throws(
    () => selectParts(parts, ["alpha", "nope", "alsoNope"]),
    /Unknown part\(s\): nope, alsoNope\. Available: alpha, beta, gamma/
  );
});

test("selectSuites handles defaults, --list, suite-only filtering, and unknown parts", () => {
  const layoutParts = [{ name: "editing" }, { name: "undoDrawer" }];
  const foldParts = [{ name: "check" }];

  const both = selectSuites([], { layoutParts, foldParts });
  assert.equal(both.length, 2);
  assert.deepEqual(
    both.map(s => ({ name: s.name, needsServer: s.needsServer, args: s.args })),
    [
      { name: "test/layout_browser.js", needsServer: true, args: [] },
      { name: "test/fold_browser.js", needsServer: false, args: [] },
    ]
  );

  const onlyLayout = selectSuites(["undoDrawer"], { layoutParts, foldParts });
  assert.deepEqual(
    onlyLayout.map(s => ({ name: s.name, needsServer: s.needsServer, args: s.args })),
    [{ name: "test/layout_browser.js", needsServer: true, args: ["undoDrawer"] }]
  );

  // Fold-only selection must not require the HTTP static server.
  const onlyFold = selectSuites(["check"], { layoutParts, foldParts });
  assert.deepEqual(
    onlyFold.map(s => ({ name: s.name, needsServer: s.needsServer, args: s.args })),
    [{ name: "test/fold_browser.js", needsServer: false, args: ["check"] }]
  );

  const mixed = selectSuites(["check", "editing"], { layoutParts, foldParts });
  assert.deepEqual(
    mixed.map(s => ({ name: s.name, needsServer: s.needsServer, args: s.args })),
    [
      { name: "test/layout_browser.js", needsServer: true, args: ["editing"] },
      { name: "test/fold_browser.js", needsServer: false, args: ["check"] },
    ]
  );

  const printed = [];
  assert.equal(selectSuites(["--list"], { layoutParts, foldParts, log: line => printed.push(line) }), null);
  assert.deepEqual(printed, ["editing\nundoDrawer\ncheck"]);

  assert.throws(
    () => selectSuites(["editing", "missing"], { layoutParts, foldParts }),
    /Unknown part\(s\): missing\. Available: editing, undoDrawer, check/
  );
});

test("layout_browser.js and fold_browser.js export disjoint, unique PARTS without playwright-core", () => {
  assert.equal(
    Object.keys(require.cache).some(k => k.includes("playwright-core")),
    false,
    "playwright-core must be loaded lazily"
  );
  const layoutNames = LAYOUT_PARTS.map(p => p.name);
  const foldNames = FOLD_PARTS.map(p => p.name);
  assert.ok(layoutNames.length > 0);
  assert.ok(foldNames.length > 0);
  const all = [...layoutNames, ...foldNames];
  assert.equal(new Set(all).size, all.length, "part names across suites must be unique");

  // Default selectSuites uses the real exported PARTS.
  const onlyFold = selectSuites([foldNames[0]]);
  assert.equal(onlyFold.length, 1);
  assert.equal(onlyFold[0].needsServer, false);
});

test("findBrowser resolves CHROMIUM or playwright executable and reports missing browsers clearly", () => {
  const fakePlaywright = exe => () => ({ chromium: { executablePath: () => exe } });

  assert.equal(
    findBrowser({ env: { CHROMIUM: "/bin/chromium" }, existsSync: p => p === "/bin/chromium", load: fakePlaywright("") }),
    "/bin/chromium"
  );

  assert.throws(
    () => findBrowser({ env: { CHROMIUM: "/no/such/chromium" }, existsSync: () => false, load: fakePlaywright("") }),
    err => {
      assert.equal(err.code, "BROWSER_MISSING");
      assert.match(err.message, /^Browser tests not run:.*\/no\/such\/chromium/);
      return true;
    }
  );

  assert.equal(
    findBrowser({ env: {}, existsSync: p => p === "/pw/chrome", load: fakePlaywright("/pw/chrome") }),
    "/pw/chrome"
  );

  assert.throws(
    () => findBrowser({ env: {}, existsSync: () => false, load: fakePlaywright("/pw/chrome") }),
    err => {
      assert.equal(err.code, "BROWSER_MISSING");
      assert.match(err.message, /^Browser tests not run:.*\/pw\/chrome/);
      return true;
    }
  );

  const missingModule = () => {
    const err = new Error("Cannot find module 'playwright-core'");
    err.code = "MODULE_NOT_FOUND";
    throw err;
  };
  assert.throws(
    () => findBrowser({ env: {}, existsSync: () => true, load: () => loadPlaywright(missingModule) }),
    err => err.code === "BROWSER_MISSING" && /^Browser tests not run:.*playwright-core/.test(err.message)
  );

  // Unexpected require errors must surface rather than be masked as missing browser.
  assert.throws(
    () => loadPlaywright(() => { throw new SyntaxError("broken module"); }),
    SyntaxError
  );
});

test("runParts continues after failures and collects all of them with prefix", async () => {
  const ran = [];
  const logs = [];
  const errs = [];
  const parts = [{ name: "a" }, { name: "b" }, { name: "c" }];
  const failures = await runParts(
    parts,
    async part => {
      ran.push(part.name);
      if (part.name === "a") throw new Error("first failed");
      if (part.name === "c") throw new Error("third failed");
    },
    {
      prefix: "dev/",
      log: (...args) => logs.push(args.join(" ")),
      error: (...args) => errs.push(args.join(" ")),
    }
  );

  assert.deepEqual(ran, ["a", "b", "c"]);
  assert.deepEqual(failures, [
    { name: "dev/a", message: "first failed" },
    { name: "dev/c", message: "third failed" },
  ]);
  assert.deepEqual(logs, ["PASS dev/b"]);
  assert.deepEqual(errs, ["FAIL dev/a: first failed", "FAIL dev/c: third failed"]);
});

test("reportFailures and handleMainError distinguish pass, test failure, and missing browser", () => {
  let failed = false;
  const lines = [];
  assert.equal(reportFailures([], { error: m => lines.push(m), onFail: () => { failed = true; } }), false);
  assert.equal(failed, false);
  assert.deepEqual(lines, []);

  assert.equal(
    reportFailures([{ name: "p1", message: "boom" }], { error: m => lines.push(m), onFail: () => { failed = true; } }),
    true
  );
  assert.equal(failed, true);
  assert.match(lines.join("\n"), /Failed \(1\):[\s\S]*p1: boom/);

  let code = 0;
  const errLines = [];
  const missing = Object.assign(new Error("Browser tests not run: missing"), { code: "BROWSER_MISSING" });
  handleMainError(missing, { error: m => errLines.push(m), setExitCode: c => { code = c; } });
  assert.equal(code, 2);
  assert.deepEqual(errLines, ["Browser tests not run: missing"]);

  code = 0;
  const otherErr = new Error("ordinary error");
  handleMainError(otherErr, { error: () => {}, setExitCode: c => { code = c; } });
  assert.equal(code, 1);
});

test("shortcut uses Meta on macOS and Control elsewhere", () => {
  const expected = process.platform === "darwin" ? "Meta+z" : "Control+z";
  assert.equal(shortcut("z"), expected);
});

test("CLI: --list works offline, unknown part exits 1, missing browser exits 2", () => {
  const env = { ...process.env, CHROMIUM: "/nonexistent/hazel-chromium-binary" };

  const listed = spawnSync(process.execPath, [RUN_BROWSER, "--list"], { env, encoding: "utf8" });
  assert.equal(listed.status, 0, listed.stderr);
  const names = listed.stdout.trim().split("\n");
  assert.deepEqual(names, [...LAYOUT_PARTS.map(p => p.name), ...FOLD_PARTS.map(p => p.name)]);

  const unknown = spawnSync(process.execPath, [RUN_BROWSER, "noSuchPart"], { env, encoding: "utf8" });
  assert.equal(unknown.status, 1);
  assert.match(unknown.stderr, /Unknown part\(s\): noSuchPart/);

  const missing = spawnSync(process.execPath, [RUN_BROWSER, FOLD_PARTS[0].name], { env, encoding: "utf8" });
  assert.equal(missing.status, 2);
  assert.match(missing.stderr, /^Browser tests not run:/);
  assert.doesNotMatch(missing.stderr, /Browser test suite failures:/);
});
