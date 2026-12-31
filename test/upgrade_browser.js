// Like layout_browser.js, run with playwright-core and Chromium. Serve the new
// build and its pre-upgrade dev build on one origin, with the same branch name.
// node test/upgrade_browser.js NEW_URL DEV_URL
"use strict";
const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");

const code = page => page.locator(".code-editor .code").first();
async function replace(page, text) {
  await page.bringToFront();
  await code(page).click();
  await page.keyboard.press("Control+a");
  await page.keyboard.type(text);
  await code(page).getByText(text, {exact: true}).first().waitFor();
}

// A version 1 tab can still be edited after the upgrade starts waiting.
async function blocked(context, page, current, dev) {
  const old = await context.newPage();
  await old.goto(dev + "?name=Change&share=12345");
  await code(old).getByText("12345", {exact: true}).first().waitFor();
  const [db] = await old.evaluate(() => indexedDB.databases());
  assert.equal(db.version, 1);
  await page.addInitScript(() => {
    const open = IDBFactory.prototype.open;
    window.opens = 0;
    IDBFactory.prototype.open = function (...args) {
      ++window.opens;
      const r = open.apply(this, args);
      r.addEventListener("blocked", () => { window.blocked = true; });
      return r;
    };
  });
  await page.goto(current);
  await page.waitForFunction(() => window.blocked);
  assert.equal(await page.locator("#container").innerText(),
    "Hazel was updated. Close your other Hazel tabs to go on.");
  assert.equal(await page.locator(".spinner").isVisible(), false);
  await replace(old, "67890");
  await old.close();
  await code(page).getByText("67890", {exact: true}).first().waitFor();
  assert.equal(await page.evaluate(() => window.opens), 1, "resumed the same open");
  console.log("The waiting tab opened the last edit from version 1.");
  return db.name;
}

// Version 2 must release every connection while its own page stays open.
// Abort the schema change after it gets through so version 2 can then
// reload and prove that a subsequent autosave is recoverable.
async function released(context, page, current, name) {
  const next = await context.newPage();
  await next.goto(new URL("style.css", current).href);
  await replace(page, "23456");
  await next.evaluate(name => new Promise((resolve, reject) => {
    const request = indexedDB.open(name, 3);
    request.onblocked = () => reject(Error("Version 2 held up version 3"));
    request.onupgradeneeded = () => request.transaction.abort();
    request.onerror = () => request.error.name === "AbortError"
      ? resolve() : reject(request.error);
  }), name);
  const warning = page.getByRole("alert").filter({hasText: "Copy your work"});
  await warning.waitFor();
  const journal = "hazel-pending:" + name + " scratch:Change";
  const entry = () => page.evaluate(key => localStorage.getItem(key), journal);
  assert.match(await entry(), /\(Tok 23456\)/);
  await replace(page, "34567");
  await page.waitForFunction(key => localStorage.getItem(key)?.includes("(Tok 34567)"), journal);
  assert(await warning.isVisible());
  assert.equal(await page.evaluate(() => window.opens), 1, "no stale reopen");
  await page.reload();
  await code(page).getByText("34567", {exact: true}).first().waitFor();
  assert.equal(await warning.isVisible(), false);
  console.log("Version 2 released its connections, warned and recovered the later edit.");
}

async function main() {
  const [current, dev] = process.argv.slice(2);
  assert(dev, "node test/upgrade_browser.js NEW_URL DEV_URL");
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM || "/usr/bin/chromium"});
  try {
    const context = await browser.newContext();
    const page = await context.newPage();
    const name = await blocked(context, page, current, dev);
    await released(context, page, current, name);
  } finally {
    await browser.close();
  }
}

main().catch(error => { console.error(error); process.exitCode = 1; });
