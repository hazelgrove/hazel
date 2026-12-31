// With playwright-core and Chromium, run node test/share_browser.js URL.
// Exercise Main's startup action, which the editor store tests cannot run.
"use strict";
const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");

// Fail both ways to save the imported program on the first visit only.
function failFirstSave() {
  if (sessionStorage.retried) return;
  sessionStorage.retried = "yes";
  const put = IDBObjectStore.prototype.put;
  IDBObjectStore.prototype.put = function(value, key) {
    const request = put.call(this, value, key);
    if (key === "scratch:Lost") {
      this.transaction.addEventListener("abort", () => { window.aborted = true; });
      request.addEventListener("success", () => this.transaction.abort());
    }
    return request;
  };
  const set = Storage.prototype.setItem;
  Storage.prototype.setItem = function(key, value) {
    if (key.endsWith(" scratch:Lost")) {
      sessionStorage.full = "yes";
      throw new DOMException("full", "QuotaExceededError");
    }
    return set.call(this, key, value);
  };
}

async function failedSave(browser, url) {
  const page = await browser.newPage();
  await page.addInitScript(failFirstSave);
  const link = new URL("?share=3:321&name=Lost", url);
  const tokens = page.locator("#active-code-editor .token");
  await page.goto(link.href);
  await page.waitForFunction(() => window.aborted);
  await tokens.first().waitFor();
  assert.deepEqual(await tokens.allTextContents(), ["321"]);
  const retry = page.url();
  await page.reload();
  await page.locator("#active-code-editor").waitFor();
  assert.equal(await page.evaluate(() => sessionStorage.full), "yes");
  assert.deepEqual(await tokens.allTextContents(), ["321"], "reload retries the failed import");
  assert.equal(retry, link.href);
  await page.waitForURL(address => !address.search);
}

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
    await page.goto(new URL("?share=3%3A999&name=Example", url).href);
    await tokens.first().waitFor();
    await page.waitForURL(address => !address.search, {timeout: 10000});
    assert.deepEqual(await tokens.allTextContents(), ["999"]);
    await page.reload();
    await tokens.first().waitFor();
    assert.deepEqual(await tokens.allTextContents(), ["999"], "startup saved the import");
    assert.deepEqual(warnings, []);
    await failedSave(browser, url);
  } finally {
    await browser.close();
  }
}

check(process.argv[2]).catch(e => { console.error(e); process.exitCode = 1; });
