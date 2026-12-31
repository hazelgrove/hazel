// Serve src/web/www from the build tree. Run node test/composition_browser.js URL
// with puppeteer-core installed and CHROMIUM and FIREFOX set to the executables.
"use strict";
const assert = require("node:assert/strict");
const puppeteer = require("puppeteer-core");

const frames = page => page.evaluate(() => new Promise(resolve =>
  requestAnimationFrame(() => requestAnimationFrame(() => resolve()))));

async function key(page, key, ctrl = false) {
  if (ctrl) await page.keyboard.down("Control");
  await page.keyboard.press(key);
  if (ctrl) await page.keyboard.up("Control");
  await frames(page);
}

async function scratch(page, url) {
  await page.goto(url);
  await page.waitForSelector(".mode-name select");
  await page.select(".mode-name select", "Scratch");
  await frames(page);
  await page.waitForSelector(".code-editor");
  await page.click(".code-editor", {offset: {x: 40, y: 10}});
  await page.waitForSelector(".code-editor.selected");
  await frames(page);
}

const code = page => page.$eval(".code-editor.selected .code-text",
  el => el.innerText.replaceAll("\u200b", ""));

async function compose(page, type, data = "") {
  await page.evaluate((type, data) => {
    document.activeElement.dispatchEvent(new CompositionEvent(type, {bubbles: true, data}));
  }, type, data);
  await frames(page);
}

// Synthetic events have no default action. Simulate the browser's native
// replacement of the previous candidate before it notifies input listeners.
async function preview(page, data) {
  await compose(page, "compositionupdate", data);
  await page.evaluate(data => {
    const el = document.activeElement;
    const options = {bubbles: true, inputType: "insertCompositionText", isComposing: true, data};
    el.dispatchEvent(new InputEvent("beforeinput", options));
    el.value = data;
    el.dispatchEvent(new InputEvent("input", options));
  }, data);
  await frames(page);
}

// No candidate key may reach a command, even with isComposing missing.
async function keysBelongToBrowser(page) {
  const result = await page.evaluate(() => {
    const el = document.activeElement;
    const leaked = [];
    const record = e => leaked.push(e.key);
    for (const type of ["keydown", "keyup"]) {
      document.addEventListener(type, record);
      for (const key of ["x", "Enter", "Escape", "ArrowLeft", "Backspace", "z", "k"]) {
        const event = new KeyboardEvent(type, {key, bubbles: true, cancelable: true,
          ctrlKey: key === "z" || key === "k", isComposing: key === "Enter"});
        if (!el.dispatchEvent(event)) leaked.push("cancelled " + key);
      }
      document.removeEventListener(type, record);
    }
    return leaked;
  });
  assert.deepEqual(result, []);
  await frames(page);
}

// Only the commit changes the program. A single Undo restores it.
async function oneEdit(page, opener, data) {
  await key(page, "a", true);
  await key(page, "x");
  if (opener) await key(page, opener);
  const before = await code(page);
  await compose(page, "compositionstart");
  await preview(page, "ni");
  await keysBelongToBrowser(page);
  await preview(page, data);
  assert.equal(await code(page), before);
  await compose(page, "compositionend", data);
  assert.equal(await code(page), opener ? "x" + opener + data + opener : "x" + data);
  await key(page, "z", true);
  assert.equal(await code(page), before);
}

async function run(browser, executablePath, offset) {
  const firstPort = Number(process.env.STEVEDORE_PORTS?.split("-")[0]);
  const b = await puppeteer.launch({browser, executablePath,
    debuggingPort: firstPort ? firstPort + offset : 0});
  try {
    const page = await b.newPage();
    const errors = [];
    page.on("pageerror", e => errors.push(e.message));
    await scratch(page, process.argv[2]);
    await oneEdit(page, "", "é");
    await oneEdit(page, "#", "中文");
    await oneEdit(page, '"', "e\u0301日本語");
    assert.deepEqual(errors, []);
    console.log(await b.version(), "passed");
  } finally {
    await b.close();
  }
}

Promise.allSettled([
  run("chrome", process.env.CHROMIUM || "/usr/bin/chromium", 1),
  run("firefox", process.env.FIREFOX || "/usr/bin/firefox", 2),
]).then(results => {
  for (const result of results) if (result.status === "rejected") {
    console.error(result.reason);
    process.exitCode = 1;
  }
});
