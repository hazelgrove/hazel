// Like layout_browser.js, run with playwright-core and a Chromium executable.
// node test/derivation_menu.js
"use strict";
const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");

async function checkMenu(page) {
  const css = require("node:fs").readFileSync("src/web/www/style/exercise-mode.css", "utf8");
  await page.setContent(`<style>${css}</style>
  <div class="deduction-label-wrapper" style="position:absolute;top:200px;left:100px">
    <span class="deduction-label">Rule</span>
    <div class="dropdown"><div class="named-menu-item">Example</div></div>
  </div>`);
  const menu = page.locator(".dropdown");
  assert.equal(await menu.isVisible(), false);
  await page.locator(".deduction-label").hover();
  assert(await menu.isVisible(), "opens immediately");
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
}

(async () => {
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM || "/usr/bin/chromium"});
  try { await checkMenu(await browser.newPage()); }
  finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
