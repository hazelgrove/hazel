// Run like layout_browser.js with playwright-core and Chromium. Use the actual
// import order and both shapes produced by FoldProj.view.
"use strict";
const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");
const path = require("node:path");

async function check(page) {
  await page.goto(require("node:url").pathToFileURL(__filename).href);
  await page.setContent(`<div class="projectors"><div class="base">
    <div class="projector fold"><div>A<div class="hover-view">preview</div></div></div>
    <div class="projector fold" style="left:100px"><label class="fold-always-render">
      <input type="checkbox" class="fold-toggle-checkbox">B
      <div class="hover-view always-render">preview</div>
    </label></div>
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
  const label = page.locator("label");
  await label.hover();
  assert((await levels())[1] < expanded, "hidden preview stays below open one");
  await label.click();
  assert((await levels())[1] > expanded, "hovered checkbox preview wins");
  await page.locator(".projector").first().hover();
  const [hover, checked] = await levels();
  assert(hover > checked && checked > closed, "hovered first preview wins");
}

(async () => {
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM || "/usr/bin/chromium"});
  try {
    await check(await browser.newPage());
  } finally {
    await browser.close();
  }
})().catch(e => { console.error(e); process.exitCode = 1; });
