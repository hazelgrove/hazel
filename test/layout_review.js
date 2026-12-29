// node test/layout_review.js URL [DEV_URL] with the same setup as layout_browser.js.
// Keep these geometry reads outside the layout-count comparison.
"use strict";
const assert = require("node:assert/strict");
const {chromium} = require("playwright-core");
const {cards, harness, position, probe, scratch, settle} = require("./layout_browser");

async function drawer({page}) {
  await page.setViewportSize({width: 620, height: 500});
  await scratch(page, cards, "Rank");
  const display = await probe(page, "s", 1);
  await display.focus();
  await settle(page);
  const press = async key => {
    await page.keyboard.press(key);
    await settle(page);
    return position(page);
  };
  const hand = await press("ArrowRight");
  assert(hand.sample && hand.left > 0);
  // A change to the editor's min-width can trigger a second browser layout
  // before paint. Observe its resulting border box independently of Hazel.
  await page.evaluate(() => {
    const editor = document.querySelector(".code-editor.selected");
    window.overhangs = [];
    const observer = new ResizeObserver(() => {
      const stripe = editor.querySelector(".below-wrapper");
      if (stripe) overhangs.push(stripe.getBoundingClientRect().right -
        editor.getBoundingClientRect().right);
    });
    observer.observe(editor);
    window.stopWatching = () => observer.disconnect();
  });
  await settle(page);
  const open = await press("Control+ArrowDown");
  assert(open.drawer);
  const stripe = await page.evaluate(() => {
    stopWatching();
    return overhangs;
  });
  await press("ArrowRight");
  await press("ArrowLeft");
  await press("Control+ArrowUp");
  const undo = await press("Control+z");
  assert(await page.locator(".live-offside:focus").count());
  const redo = await press("Control+Shift+z");
  assert(undo.drawer && !redo.drawer);
  assert(await page.locator(".live-offside:focus").count());
  return {stripe, undo, redo};
}

async function slides({page}) {
  await page.setViewportSize({width: 980, height: 245});
  await page.locator(".mode-name select").selectOption("Tutorial");
  await settle(page);
  const select = page.locator("#slide-navigation select").last();
  const scroll = async top => {
    await page.locator("#main").evaluate((m, y) => { m.scrollTop = y; }, top);
    await settle(page);
  };
  const change = async (...indices) => {
    await select.evaluate((s, values) => {
      for (const i of values) {
        s.selectedIndex = i;
        s.dispatchEvent(new Event("change", {bubbles: true}));
      }
    }, indices);
    await settle(page);
    assert.equal(await select.evaluate(s => s.selectedIndex), indices.at(-1));
    return page.locator("#main").evaluate(m => m.scrollTop);
  };
  await change(0);
  await scroll(130);
  await change(1);
  await scroll(60);
  assert.equal(await change(0), 130);
  assert.equal(await change(1, 0), 130);
  return change(1);
}

async function review(url, check) {
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM || "/usr/bin/chromium"});
  try {
    const h = await harness(browser, url, check);
    const {stripe, undo, redo} = await drawer(h);
    const restored = await slides(h);
    console.log(url, {stripe, undo, redo, restored, errors: h.errors});
    const failures = [];
    if (!stripe.length || Math.abs(stripe[0]) > 1) failures.push("first drawer width");
    if (!undo.sample || !redo.sample) failures.push("focused sample across undo and redo");
    if (restored !== 60) failures.push("second slide's scroll");
    if (check) {
      assert.deepEqual(h.errors, []);
      assert.deepEqual(failures, []);
    }
  } finally {
    await browser.close();
  }
}

const [url, dev] = process.argv.slice(2);
assert(url, "node test/layout_review.js URL [DEV_URL]");
Promise.all([review(url, true), dev && review(dev, false)])
  .catch(e => { console.error(e); process.exitCode = 1; });
