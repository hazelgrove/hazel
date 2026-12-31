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
  // Advance the actual transition into the grace period, without a timer.
  await menu.evaluate(el => {
    for (const transition of el.getAnimations()) {
      transition.pause();
      transition.currentTime = 90;
    }
  });
  assert(await menu.isVisible(), "survives a slip");
  await menu.hover();
  await menu.evaluate(el => el.getAnimations().forEach(a => a.finish()));
  assert(await menu.isVisible(), "return cancels hiding");
  await page.mouse.move(500, 400);
  await menu.evaluate(el => el.getAnimations().forEach(a => a.finish()));
  assert.equal(await menu.isVisible(), false, "closes after leaving");
}

(async () => {
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM || "/usr/bin/chromium"});
  try { await checkMenu(await browser.newPage()); }
  finally { await browser.close(); }
})().catch(error => { console.error(error); process.exitCode = 1; });
