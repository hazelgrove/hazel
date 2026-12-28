// Run node test/layout_browser.js URL with playwright-core, as for the
// typing benchmark. A synthetic click would go through a stepper covering
// the command, and a stand-in page has no CSS stacking contexts.
"use strict";
const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");

const frames = page => page.evaluate(() => new Promise(resolve =>
  requestAnimationFrame(() => requestAnimationFrame(() => resolve()))));

async function scratch(page, source, token) {
  await page.locator(".mode-name select").selectOption("Scratch");
  await page.locator("#page").focus();
  await frames(page);
  await page.locator(".code-editor").first().click({position: {x: 50, y: 10}});
  await page.keyboard.press("Control+a");
  await frames(page);
  await page.evaluate(text => navigator.clipboard.writeText(text), source);
  await page.keyboard.press("Control+v");
  await page.getByText(token, {exact: true}).first().waitFor();
  await frames(page);
}

async function probeAt(page, name, occurrence) {
  const term = page.locator(".code-editor").first()
    .getByText(name, {exact: true}).nth(occurrence);
  await term.scrollIntoViewIfNeeded();
  const r = await term.boundingBox();
  await page.mouse.click(r.x + r.width - 1, r.y + r.height / 2);
  await frames(page);
  await page.keyboard.press("Control+e");
  const probe = page.locator(".offside-wrapper .live-offside");
  await probe.locator(".sample").first().waitFor();
  await probe.focus();
  await frames(page);
  return probe;
}

// Record actual delivery of measurements without prompting a layout.
function observeDrawers() {
  window.stepsMeasured = [];
  window.ResizeObserver = class extends ResizeObserver {
    constructor(callback) {
      super((entries, observer) => {
        for (const e of entries) {
          if (e.target.matches(".steps-drawer")) {
            stepsMeasured.push(e.borderBoxSize[0].blockSize);
          }
        }
        callback(entries, observer);
      });
    }
  };
}

// A stepper never covers the sample's menu, and the next sample gets its
// own measurement even when the drawer keeps exactly the same size.
async function switchCalls(page) {
  await scratch(page, "let f = fun x -> x in (f(1), f(2))", "f");
  const probe = await probeAt(page, "x", 1);
  for (const [key, value] of [[null, "1"], ["ArrowRight", "2"], ["ArrowLeft", "1"]]) {
    if (key) {
      await probe.focus();
      await page.keyboard.press(key);
      await frames(page);
    }
    const sample = probe.locator(".sample").first();
    assert.equal((await sample.innerText()).replaceAll("\u200b", "").trim(), value);
    if (key === "ArrowLeft") await page.keyboard.press("/");
    else await sample.click({button: "right"});
    const show = probe.getByText("Show steps", {exact: true});
    await show.waitFor();
    await frames(page);
    assert(await show.evaluate(el => {
      const r = el.getBoundingClientRect();
      return el.contains(document.elementFromPoint(r.x + r.width / 2, r.y + r.height / 2));
    }), "Show steps must receive the click above the old stepper");
    await show.click();
    const steps = page.locator(".steps-drawer");
    await steps.waitFor();
    await frames(page);
    const lines = (await steps.innerText()).replaceAll("\u200b", "").trim().split("\n");
    assert.equal(lines.at(-1), value, "steps show this call's argument");
    const reports = await page.evaluate(() => stepsMeasured.splice(0));
    assert.deepEqual(reports, [(await steps.boundingBox()).height], "one resize report for this call");
  }
}

async function main(url) {
  const browser = await chromium.launch({
    executablePath: process.env.CHROMIUM || "/usr/bin/chromium",
    args: ["--disable-dev-shm-usage"],
  });
  try {
    const page = await browser.newPage({
      permissions: ["clipboard-read", "clipboard-write"],
      viewport: {width: 900, height: 700},
    });
    const errors = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.addInitScript(observeDrawers);
    await page.goto(url);
    await switchCalls(page);
    assert.deepEqual(errors, []);
    console.log("Passed in Chromium", browser.version());
  } finally {
    await browser.close();
  }
}

main(process.argv[2]).catch(e => {
  console.error(e);
  process.exitCode = 1;
});
