// node test/fold_browser.js [URL] with playwright-core and Chromium.
// Supply the URL of a running Hazel for live editor and result gestures.
"use strict";
const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");
const path = require("node:path");

async function check(page) {
  await page.goto(require("node:url").pathToFileURL(__filename).href);
  await page.setContent(`<div class="projectors"><div class="base">
    <div class="projector fold"><div>A<div class="hover-view">preview</div></div></div>
    <div class="projector fold" style="left:100px"><div>B</div></div>
    <div class="projector fold" style="left:200px"><div>C</div></div>
    <div class="projector" style="left:300px">D</div>
  </div></div>`);
  for (const file of ["variables.css", "projectors/proj-base.css"])
    await page.addStyleTag({url: require("node:url").pathToFileURL(
      path.resolve(__dirname, "../src/web/www/style", file)).href});
  const levels = () => page.locator(".projector").evaluateAll(nodes =>
    nodes.map(n => Number(getComputedStyle(n).zIndex)));
  const [expanded, hidden, closed, base] = await levels();
  assert(expanded > closed, "expanded preview above later closed fold");
  assert.equal(closed, base);
  assert.equal(hidden, base);
  const label = page.locator(".projector > div").nth(1);
  await label.hover();
  assert((await levels())[1] < expanded, "hidden preview stays below open one");
  await label.evaluate(el => el.insertAdjacentHTML("beforeend", '<div class="hover-view">preview</div>'));
  assert((await levels())[1] > expanded, "hovered second preview wins");
  await page.locator(".projector").first().hover();
  const [hover, checked] = await levels();
  assert(hover > checked && checked > closed, "hovered first preview wins");
}

const source = ".code-editor:not(.drops-edits)";
const fold = source + " .projector.fold";
const preview = fold + " .hover-view";
const load = async (page, text) => {
  const url = new URL(process.argv[2]);
  url.searchParams.set("share", encodeURIComponent(text));
  url.searchParams.set("name", "Folds");
  await page.goto(url.href);
  await page.locator(source).first().waitFor();
};

async function moveOpenFold(page) {
  const top = await page.locator(fold).evaluate(el => el.getBoundingClientRect().top);
  await page.keyboard.press("Control+Home");
  await page.keyboard.press("Enter");
  await page.waitForFunction(([selector, top]) =>
    document.querySelector(selector)?.getBoundingClientRect().top > top, [fold, top]);
  assert.equal(await page.locator(preview).count(), 1);
  await page.keyboard.press("Control+z");
  await page.waitForFunction(([selector, top]) =>
    document.querySelector(selector)?.getBoundingClientRect().top === top, [fold, top]);
  assert.equal(await page.locator(preview).count(), 1);
}

async function gestures(page) {
  await load(page, "let twice = fun n -> n + n in\n^^fold(let answer = twice(21) in\nanswer + 1)");
  const sign = page.locator(fold);
  const label = sign.locator(".fold-label");
  const box = await sign.boundingBox();
  await page.mouse.move(box.x + 5, box.y + 10);
  await page.mouse.down();
  await page.mouse.move(box.x + 150, box.y - 15, {steps: 6});
  await page.mouse.up();
  await page.locator(source + " .selected").first().waitFor();
  assert.equal(await page.locator(preview).count(), 0);
  await sign.click();
  await page.locator(preview + " .token").first().waitFor();
  assert.equal(await label.evaluate(el => getComputedStyle(el).visibility), "hidden");
  assert.equal((await sign.boundingBox()).width, box.width);
  await page.waitForFunction(selector => {
    const last = [...document.querySelectorAll(selector + " .token")].at(-1);
    const r = last.getBoundingClientRect();
    return last.contains(document.elementFromPoint(r.left + 1, r.bottom - 1))
      && r.bottom > last.closest(".code-scroll").getBoundingClientRect().bottom;
  }, preview);
  await moveOpenFold(page);
  await page.clock.fastForward(500);
  await sign.click();
  await label.waitFor();
  await page.clock.fastForward(500);
  await sign.dblclick();
  await sign.waitFor({state: "detached"});
  await page.keyboard.press("Control+z");
  await label.waitFor();
}

async function nested(page) {
  await load(page, "let y = ^^fold(1 + ^^fold(2 * 3)) in y");
  await page.locator(fold).click();
  const inner = page.locator(preview + " .nested-fold");
  await inner.click();
  await inner.locator(".hover-view .token").first().waitFor();
  await page.clock.fastForward(500);
  await inner.dblclick();
  await inner.waitFor({state: "detached"});
  assert.match(await page.locator(preview).innerText(), /1 \+ 2 \* 3/);
  await page.keyboard.press("Control+z");
  await inner.waitFor();
}

async function result(page) {
  await load(page, "fun x -> x + 1");
  const value = page.locator(".drops-edits .projector.fold");
  await value.dblclick();
  await value.locator(".hover-view .token").first().waitFor();
}

(async () => {
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM || "/usr/bin/chromium"});
  try {
    await check(await browser.newPage());
    if (process.argv[2]) {
      const page = await browser.newPage();
      await page.clock.install();
      await gestures(page);
      await nested(page);
      await result(page);
    }
  } finally {
    await browser.close();
  }
})().catch(e => { console.error(e); process.exitCode = 1; });
