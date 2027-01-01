// Run with Playwright against a built preview. Each iteration gets a fresh context.
// Keep the raw observations so slow clicks, page errors and timeouts stay visible.
const { chromium, firefox } = require("playwright");
const assert = require("node:assert/strict");
const firstView = require("./tree-first-view.cjs");
const os = require("node:os");

const [url, engine = "firefox", runs = "3", clicks = "5", mode] = process.argv.slice(2);
assert(url && [chromium.name(), firefox.name()].includes(engine) && (!mode || mode === "--wide"),
  "node scripts/tree-perf.cjs <part9b.html URL> [firefox|chromium] [runs] [clicks] [--wide]");
for (const n of [runs, clicks]) assert(Number.isSafeInteger(+n) && +n > 0);

async function measure(browser) {
  const page = await browser.newPage({viewport: {width: 1600, height: 950}});
  const errors = [];
  page.on("pageerror", e => errors.push(e.message));
  page.on("console", msg => {
    if (msg.type() === "error") console.error(msg.text().slice(0, 250));
    // The surface can recover on a later update, hiding a failed frame.
    if (msg.text().startsWith("Hazel surface:")) errors.push(msg.text().slice(0, 250));
  });
  page.setDefaultTimeout(180000);
  try {
    await page.addInitScript(() => {
      // Observe only the evaluator. Do not decode messages or touch the
      // worker protocol. Each action waits for its own result before the next.
      const evaluator = new WeakSet();
      window.Worker = class extends Worker {
        constructor(url, ...args) {
          super(url, ...args);
          if (new URL(url, document.baseURI).pathname.endsWith("/worker.js")) {
            evaluator.add(this);
            this.addEventListener("message", ({data}) => {
              // Both the original string and the tagged response carry
              // one marshaled byte string. Exclude the envelope overhead.
              const payload = Array.isArray(data) ? data.at(-1) : data;
              window.treeMessage?.("receive", typeof payload === "string" ? payload.length : null);
            });
          }
        }
        postMessage(...args) {
          if (evaluator.has(this)) window.treeMessage?.("send");
          return super.postMessage(...args);
        }
      };
      const times = window.treeTimings = {};
      // Observe the editor while it loads. No whole-page queries during clicks.
      const observer = new MutationObserver(() => {
        if (!times.panel && document.querySelector(".tree-study")) times.panel = performance.now();
        if (!times.diagram && document.querySelector('hazel-tree [data-id="base"][aria-pressed=true]'))
          times.diagram = performance.now();
        if (!times.result && /rpm\s*=\s*2\b/.test(document.querySelector(".cell-result")?.textContent)) times.result = performance.now();
        if (times.diagram && times.result && times.panel) observer.disconnect();
      });
      observer.observe(document, {childList: true, subtree: true, characterData: true, attributes: true, attributeFilter: ["aria-pressed"]});
    });
    await page.goto(url);
    await page.locator(".tree-study canvas").first().waitFor();
    await page.waitForFunction(() => (window.treeTimings.diagram && window.treeTimings.result)
      || document.querySelector("hazel-tree[data-surface-error]"));
    assert(await page.evaluate(() => !!window.treeTimings.diagram), "Diagram failed to mount");
    const inView = await page.locator(".tree-study").first().evaluate(firstView);
    const measurements = await page.evaluate(async ({n, wide, inView}) => {
      const panel = document.querySelector(".tree-study");
      const canvas = panel.querySelector("canvas");
      const result = document.querySelector(".cell-result");
      const label = panel.querySelector(".tree-controls span");
      const button = name => [...panel.querySelectorAll("button")].find(b => b.textContent === name);
      const frame = () => new Promise(resolve => requestAnimationFrame(resolve));
      const wait = ms => new Promise(resolve => setTimeout(resolve, ms));
      const until = async predicate => {
        const end = performance.now() + 15000;
        while (!predicate()) {
          if (performance.now() > end) throw Error("Tree control or result failed to update");
          await frame();
        }
      };
      button("Pause orbit").click();
      await until(() => /moving\s*=\s*false/.test(result.textContent));
      const diagram = panel.querySelector("section");
      // Offscreen canvases suspend their animation clock in both modes.
      if (!inView) canvas.scrollIntoView({block:"center"});
      await frame();
      await frame();
      // Widen through real controls so this exercises all intermediate
      // diagrams and their transitions before timing the largest fan.
      if (wide) {
        for (const side of ["up", "down"]) {
          for (const level of [3, 4]) {
            panel.querySelector(`button[title="More levels ${side}"]`).click();
            const expected = new RegExp(side + "\\s*=\\s*" + level + "\\b");
            await until(() => expected.test(result.textContent)
              && diagram.querySelector("svg:not([data-moving])"));
          }
        }
      }
      const measureChange = async (dispatch, changed, matches) => {
        await frame();
        const row = {};
        const observe = new MutationObserver(() => {
          if (row.label == null && changed()) row.label = elapsed();
          if (row.result == null && matches.test(result.textContent)) row.result = elapsed();
        });
        const opts = {childList: true, subtree: true, characterData: true};
        observe.observe(panel, opts);
        observe.observe(result, opts);
        const start = performance.now();
        const elapsed = () => Math.round(performance.now() - start);
        window.treeMessage = (direction, bytes) => {
          if (row.result != null) return;
          if (direction === "send") {
            row.send ??= elapsed();
            row.requests = (row.requests ?? 0) + 1;
          } else if (row.send != null) {
            row.lastMessage = elapsed();
            (row.replyBytes ??= []).push(bytes);
            row.messages = (row.messages ?? 0) + 1;
          }
        };
        dispatch();
        row.handler = elapsed();
        // The first frame observes the updated label. The following frame
        // bounds the next opportunity to paint it, even with a busy main thread.
        await frame();
        await until(() => row.label != null);
        await frame();
        row.paintBound = elapsed();
        await until(() => row.result != null);
        window.treeMessage = null;
        observe.disconnect();
        if (canvas !== panel.querySelector("canvas")) throw Error("Canvas replaced");
        return row;
      };
      const clicks = [], navigation = [];
      for (let i = 0; i < n; i++) {
        await wait(250);
        const next = i % 2 ? 2 : 3;
        const target = button(i % 2 ? "Slower" : "Faster");
        clicks.push(await measureChange(() => target.click(),
          () => label.textContent === next + " rpm", new RegExp("rpm\\s*=\\s*" + next + "\\b")));
      }
      diagram.focus();
      for (let i = 0; i < n; i++) {
        // Slow frames can outlast the nominal animation duration.
        await until(() => diagram.querySelector("svg:not([data-moving])"));
        const next = i % 2 ? "base" : "B1";
        const key = i % 2 ? "ArrowDown" : "ArrowUp";
        navigation.push(await measureChange(() => {
          for (const type of ["keydown", "keyup"])
            diagram.dispatchEvent(new KeyboardEvent(type, {key, code: key, bubbles: true, cancelable: true}));
        }, () => diagram.querySelector('[aria-pressed=true]')?.dataset.id === next,
        new RegExp('focus\\s*=\\s*"' + next + '"')));
      }
      return {startup: {...window.treeTimings, inView}, clicks, navigation, jit: window.hazelJit?.counts};
    }, {n:+clicks, inView, wide:mode === "--wide"});
    assert.deepEqual(errors, []);
    console.log(JSON.stringify({url, engine, mode, version: browser.version(), load: os.loadavg(), ...measurements}));
  } catch (error) {
    console.error(url, errors, await page.evaluate(() => ({
      times: window.treeTimings,
      surface: document.querySelector("hazel-tree")?.dataset.surfaceError,
      result: document.querySelector(".cell-result")?.textContent.slice(0, 250)
    })).catch(() => null));
    throw error;
  } finally {
    await page.close();
  }
}

(async () => {
  const browser = engine === "firefox" ? await firefox.launch()
    : await chromium.launch({args: ["--enable-unsafe-swiftshader"]});
  try {
    for (let i = 0; i < +runs; i++) await measure(browser);
  } finally {
    await browser.close();
  }
})().catch(error => {console.error(error); process.exitCode = 1;});
