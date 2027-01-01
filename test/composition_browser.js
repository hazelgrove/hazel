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
  const value = await page.evaluate((type, data) => {
    const el = document.activeElement;
    el.dispatchEvent(new CompositionEvent(type, {bubbles: true, data}));
    return el.value;
  }, type, data);
  await frames(page);
  return value;
}

// Synthetic events have no default action. Simulate the browser's native
// replacement of the previous candidate before it notifies input listeners.
async function preview(page, data, value = data) {
  await compose(page, "compositionupdate", data);
  await page.evaluate((data, value) => {
    const el = document.activeElement;
    const options = {bubbles: true, inputType: "insertCompositionText", isComposing: true, data};
    el.dispatchEvent(new InputEvent("beforeinput", options));
    el.value = value;
    el.dispatchEvent(new InputEvent("input", options));
  }, data, value);
  await frames(page);
}

// No candidate key may reach a command, even with isComposing missing.
async function keysBelongToBrowser(page, boundary = false) {
  const result = await page.evaluate(boundary => {
    const el = document.activeElement;
    const leaked = [];
    const record = e => leaked.push(e.key);
    for (const type of ["keydown", "keyup"]) {
      document.addEventListener(type, record);
      const keys = boundary ? ["Process", "Enter"]
        : ["x", "Enter", "Escape", "ArrowLeft", "Backspace", "z", "k"];
      for (const key of keys) {
        const event = new KeyboardEvent(type, {key, bubbles: true, cancelable: true,
          keyCode: key === "Process" ? 229 : 0,
          ctrlKey: key === "z" || key === "k", isComposing: key === "Enter"});
        if (!el.dispatchEvent(event)) leaked.push("cancelled " + key);
      }
      document.removeEventListener(type, record);
    }
    return leaked;
  }, boundary);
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

// A commit with no input notification still works. A final browser input
// after compositionend must not repeat it, including over selected code.
async function replacement(page) {
  await key(page, "a", true);
  await key(page, "x");
  await key(page, "a", true);
  await compose(page, "compositionstart");
  await compose(page, "compositionend", "한국");
  await page.evaluate(() => {
    const el = document.activeElement;
    el.value = "한국";
    el.dispatchEvent(new InputEvent("input", {
      bubbles: true, inputType: "insertFromComposition", data: el.value,
    }));
  });
  await frames(page);
  assert.equal(await code(page), "한국");
  await key(page, "z", true);
  assert.equal(await code(page), "x");
  await key(page, "q");
  assert.equal(await code(page), "q");
  for (let i = 0; i < 2; i++) {
    await compose(page, "compositionstart");
    await compose(page, "compositionend", "한국");
  }
  assert.equal(await code(page), "q한국한국");
}

// A word inserted before existing text leaves the caret after the word.
async function prepend(page) {
  await key(page, "a", true);
  await key(page, "x");
  await key(page, "ArrowLeft");
  await compose(page, "compositionstart");
  await compose(page, "compositionend", "日本語");
  await key(page, "y");
  assert.equal(await code(page), "日本語yx");
}

const setCandidate = (cdp, text) => cdp.send("Input.imeSetComposition", {
  text, selectionStart: text.length, selectionEnd: text.length,
});

// Drive Chromium's own editing machinery as well as dispatching events.
async function nativeComposition(page) {
  const cdp = await page.createCDPSession();
  await key(page, "a", true);
  await key(page, "x");
  for (const text of ["ri", "日本"]) {
    await setCandidate(cdp, text);
    await frames(page);
    assert.equal(await page.evaluate(() => document.activeElement.value), text);
    assert.equal(await code(page), "x");
  }
  await cdp.send("Input.insertText", {text: "日本語"});
  await frames(page);
  assert.equal(await code(page), "x日本語");
  await key(page, "z", true);
  assert.equal(await code(page), "x");
}

// The click ends composition before it moves the code caret.
async function clickDuringComposition(page, selected) {
  const cdp = await page.createCDPSession();
  await key(page, "a", true);
  await key(page, "x");
  if (selected) await key(page, "a", true);
  await setCandidate(cdp, "に");
  await frames(page);
  await page.click(".code-editor.selected .code-text", {offset: {x: 1, y: 6}});
  await frames(page);
  assert.equal(await code(page), selected ? "に" : "xに");
  await key(page, "z", true);
  assert.equal(await code(page), "x");
  await key(page, "q");
  assert.equal(await code(page), selected ? "q" : "xq");
}

// Pressing Next Problem during composition finishes it at the old selection
// before moving the caret to the next problem.
async function nextProblemDuringComposition(page) {
  const cdp = await page.createCDPSession();
  await key(page, "a", true);
  await key(page, "Backspace");
  for (const ch of "1+b") await key(page, ch);
  await page.click(".problems-button");
  await page.waitForSelector('[title="Next Problem (Tab)"]');
  await page.focus(".code-editor.selected");
  await frames(page);
  await key(page, "Home");
  await page.keyboard.down("Shift");
  await page.keyboard.press("ArrowRight");
  await page.keyboard.up("Shift");
  await frames(page);
  await setCandidate(cdp, "に");
  await frames(page);
  await page.click('[title="Next Problem (Tab)"]');
  await frames(page);
  assert.equal(await code(page), "に+b");
  await key(page, "z");
  assert.equal(await code(page), "に+zb");
  await key(page, "z", true);
  assert.equal(await code(page), "に+b");
  await key(page, "z", true);
  assert.equal(await code(page), "1+b");
  await page.click(".problems-button");
  await frames(page);
}

// The palette takes focus before running Probe. Its opener identifies
// the sum in 1+2, where the caret alone would indicate a number.
async function probeFromPalette(page) {
  await key(page, "a", true);
  await key(page, "Backspace");
  for (const ch of "1+2") await key(page, ch);
  await key(page, "a", true);
  await key(page, "p", true);
  await key(page, "Enter", true);
  await page.waitForSelector(".live-offside:focus");
  await key(page, "k", true);
  await page.waitForSelector("#ninja-keys:focus-within");
  for (const ch of "probe") await key(page, ch);
  await key(page, "Enter");
  await page.waitForSelector(".code-editor-input:focus");
  assert.equal(await page.evaluate(() =>
    document.querySelectorAll(".code-editor.selected [data-probe-id]").length), 0);
}

// An empty end or a blur with composition still pending creates no edit.
async function cancellation(page) {
  await key(page, "a", true);
  await key(page, "x");
  await key(page, "y");
  await compose(page, "compositionstart");
  await preview(page, "candidate");
  assert.deepEqual(await page.evaluate(() => {
    const el = document.activeElement;
    const caret = document.querySelector(".code-editor.selected #caret");
    return [el.tagName, el.value, getComputedStyle(el).opacity,
      el.style.top === caret.style.top,
      el.style.left === caret.style.left];
  }), ["TEXTAREA", "candidate", "1", true, true]);
  await compose(page, "compositionend");
  await compose(page, "compositionstart");
  await preview(page, "more");
  await page.focus("#page");
  await page.focus(".code-editor.selected");
  await compose(page, "compositionend", "late");
  assert.equal(await code(page), "xy");
  await key(page, "z", true);
  assert.equal(await code(page), "x");
}

async function openProjector(page) {
  await key(page, "a", true);
  await key(page, "Backspace");
  await key(page, '"');
  await key(page, "a");
  await key(page, "Enter");
  await page.waitForSelector(".text-projector-input:focus");
}

// Cancel restores both the selected text and the direction of the selection.
async function cancelReplacement(page, native) {
  await openProjector(page);
  await page.evaluate(() => document.activeElement.setSelectionRange(0, 1, "backward"));
  if (native) {
    const cdp = await page.createCDPSession();
    await setCandidate(cdp, "n");
    assert.equal(await page.evaluate(() => document.activeElement.value), "n\n");
    await setCandidate(cdp, "");
    await frames(page);
  } else {
    await compose(page, "compositionstart");
    await preview(page, "n", "n\n");
    assert.equal(await compose(page, "compositionend"), "a\n");
  }
  assert.deepEqual(await page.evaluate(() => {
    const el = document.activeElement;
    return [el.value, el.selectionStart, el.selectionEnd, el.selectionDirection];
  }), ["a\n", 0, 1, "backward"]);
  await key(page, "q");
  assert.equal(await page.evaluate(() => document.activeElement.value), "q\n");
  await page.focus(".code-editor.selected");
}

// Wait for the virtual DOM to try writing this field, not just a frame.
async function redrawDuringPreview(page) {
  await page.evaluate(() => {
    const field = document.activeElement;
    const proto = window.SoftSetHook.prototype;
    const original = proto.hook;
    window.fieldRedrawn = false;
    proto.hook = function (node, name) {
      const result = original.call(this, node, name);
      if (node === field && name === "value") {
        proto.hook = original;
        window.fieldRedrawn = true;
      }
      return result;
    };
    // A font change invalidates cached projector views (Page.SetFontMetrics).
    document.querySelector("#font-specimen").style.fontSize = "24px";
  });
  await page.waitForFunction(() => window.fieldRedrawn, {timeout: 5000});
}

// A text projector retains its surrounding text and original Undo selection.
async function projector(page) {
  await openProjector(page);
  const state = () => page.evaluate(() => {
    const el = document.activeElement;
    return [el.value, el.selectionStart, el.selectionEnd];
  });
  await page.evaluate(() => document.activeElement.setSelectionRange(0, 1));
  assert.deepEqual(await state(), ["a\n", 0, 1]);
  await compose(page, "compositionstart");
  await preview(page, "ni", "ni\n");
  await redrawDuringPreview(page);
  assert.equal((await state())[0], "ni\n");
  await keysBelongToBrowser(page);
  await preview(page, "你好", "你好\n");
  await compose(page, "compositionend", "你好");
  assert.equal((await state())[0], "你好\n");
  await key(page, "z", true);
  assert.deepEqual(await state(), ["a\n", 0, 1]);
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
    await keysBelongToBrowser(page, true);
    await oneEdit(page, "", "é");
    await oneEdit(page, "#", "中文");
    await oneEdit(page, '"', "e\u0301日本語");
    await replacement(page);
    await prepend(page);
    if (browser === "chrome") {
      await nativeComposition(page);
      await clickDuringComposition(page, false);
    }
    await cancellation(page);
    if (browser === "chrome") {
      await clickDuringComposition(page, true);
      await nextProblemDuringComposition(page);
      await probeFromPalette(page);
      await cancelReplacement(page, true);
    }
    await cancelReplacement(page, false);
    await projector(page);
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
