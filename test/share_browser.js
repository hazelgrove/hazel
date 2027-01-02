// With playwright-core and Chromium, run node test/share_browser.js URL.
// Exercise Main's startup action, which the editor store tests cannot run.
"use strict";
const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");

async function check(url) {
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM || "/usr/bin/chromium"});
  try {
    const page = await browser.newPage();
    const warnings = [];
    page.on("dialog", dialog => {
      warnings.push(dialog.message());
      return dialog.accept();
    });
    const tokens = page.locator("#active-code-editor .token");
    await page.goto(new URL("?n=3&name=Example&share=999", url).href);
    await tokens.first().waitFor();
    await page.waitForURL(address => !address.search, {timeout: 10000});
    assert.deepEqual(await tokens.allTextContents(), ["999"]);
    await page.reload();
    await tokens.first().waitFor();
    assert.deepEqual(await tokens.allTextContents(), ["999"], "startup saved the import");
    assert.deepEqual(warnings, []);
  } finally {
    await browser.close();
  }
}

check(process.argv[2]).catch(e => { console.error(e); process.exitCode = 1; });
