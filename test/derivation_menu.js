// Like layout_browser.js, run with playwright-core and a Chromium executable.
// node test/derivation_menu.js
"use strict";
const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");

async function checkMenu(page) {
  const css = require("node:fs").readFileSync("src/web/www/style/exercise-mode.css", "utf8");
  await page.setContent(`<style>${css}</style>
  <div id="pane" style="position:absolute;top:0;left:0;width:200px;height:300px;overflow:auto">
    <div class="deduction-label-wrapper" style="position:absolute;top:200px;left:100px">
      <span class="deduction-label">Rule</span>
      <div class="dropdown"><div class="named-menu-item" style="width:150px">Example</div></div>
    </div>
  </div>`);
  const menu = page.locator(".dropdown");
  // How far the menu makes the pane scroll sideways.
  const extra = () => page.locator("#pane").evaluate(el => el.scrollWidth - el.clientWidth);
  assert.equal(await menu.isVisible(), false);
  assert.equal(await extra(), 0, "a closed menu takes no room");
  await page.locator(".deduction-label").hover();
  assert(await menu.isVisible(), "opens immediately");
  assert(await extra() > 0, "an open menu can be scrolled to");
  await menu.hover();
  await page.mouse.move(500, 400);
  // Advance the actual transition without waiting on a real-time timer.
  const setTransitionTime = time =>
    menu.evaluate((el, ms) => {
      const transitions = el.getAnimations();
      if (transitions.length === 0) {
        throw new Error("expected a close transition");
      }
      for (const transition of transitions) {
        transition.pause();
        transition.currentTime = ms;
      }
    }, time);
  await setTransitionTime(90);
  assert(await menu.isVisible(), "survives a slip");
  await menu.hover();
  await menu.evaluate(el => el.getAnimations().forEach(a => a.finish()));
  assert(await menu.isVisible(), "return cancels hiding");
  await page.mouse.move(500, 400);
  await setTransitionTime(290);
  assert(await menu.isVisible(), "stays open until the 300ms deadline");
  await setTransitionTime(310);
  assert.equal(await menu.isVisible(), false, "closes after the 300ms deadline");
  assert.equal(await extra(), 0, "takes no room once closed again");
}

(async () => {
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM || "/usr/bin/chromium"});
  try { await checkMenu(await browser.newPage()); }
  finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
