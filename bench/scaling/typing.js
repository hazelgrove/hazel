// Build each checkout with dune build --profile release src. Serve each
// _build/default/src/web/www and pass both URLs and the new scaling bundle.
// --actions measures the letter, Enter and Backspace of DrawingWork.measure.
// Without the flag the sample is ten successive digits in one binding.
"use strict";
const { execFileSync } = require("node:child_process");
const { loadavg } = require("node:os");

const actions = process.argv[2] === "--actions";
const [bundle, base, head, size, ...shapes] = process.argv.slice(actions ? 3 : 2);
const frames = (page) => page.evaluate(() => new Promise((resolve) =>
  requestAnimationFrame(() => requestAnimationFrame(() => resolve()))));

// Timestamp the notification before searching it. A frame callback or
// reading innerText here would include work after the token change.
function observeKeys() {
  addEventListener("keydown", ({key}) => {
    const expected = window.expected;
    if (!expected || expected.key !== key) return;
    window.expected = null;
    const start = performance.now();
    const observer = new MutationObserver(() => {
      const total = performance.now() - start;
      if (!window.code.textContent.includes(expected.text)) return;
      observer.disconnect();
      window.keyTiming = { total };
      requestAnimationFrame(() => {
        window.keyTiming.next = performance.now() - start;
      });
    });
    observer.observe(document.body, {
      characterData: true, childList: true, subtree: true,
    });
  }, true);
}

async function clickAfter(page, target) {
  const token = page.getByText(target, {exact: true}).first();
  await token.scrollIntoViewIfNeeded();
  const r = await token.boundingBox();
  await page.mouse.click(r.x + r.width - 1, r.y + r.height / 2);
  await frames(page);
  return token.evaluate(el => {
    window.code = el.closest(".code-text");
    return window.code.textContent;
  });
}

async function press(page, key, text) {
  await page.evaluate(expected => {
    if (window.code.textContent.includes(expected.text)) throw Error("already present");
    window.expected = expected;
    window.keyTiming = null;
  }, {key, text});
  await page.keyboard.press(key);
  await page.waitForFunction(() => window.keyTiming?.next !== undefined);
  await frames(page);
  return page.evaluate(() => window.keyTiming);
}

/* Start each edit at the original text. Warm up each key once on a
   fresh page. Rotate which key comes first and undo every edit. */
async function edits(page, target, round) {
  const name = "x" + Math.trunc(Number(size) / 2);
  const keys = [];
  const original = await page.getByText(name, {exact: true}).first().evaluate(
    el => el.closest(".code-text").textContent);
  if (original.split("\n").length !== Number(size)) throw Error("wrong line count");
  const order = ["a", "Enter", "Backspace"];
  for (let i = 0; i <= 3; i++) {
    const offset = (round + i) % order.length;
    for (const key of order.slice(offset).concat(order.slice(0, offset))) {
      const anchor = key === "a" ? name : target;
      if (await clickAfter(page, anchor) !== original) throw Error("undo failed");
      let text;
      if (key === "Backspace") {
        await page.keyboard.press("ArrowRight");
        await frames(page);
        text = original.replace(target + ")", target);
      } else {
        text = anchor + (key === "a" ? "a" : "\n");
      }
      const timing = await press(page, key, text);
      if (i > 0) keys.push({key, ...timing});
      await page.keyboard.press("Control+z");
      await page.waitForFunction(text =>
        Array.from(document.querySelectorAll(".code .code-text")).some(
          el => el.textContent === text), original);
      await frames(page);
    }
  }
  return keys;
}

function settledZero() {
  // Both samples end in 0. Scratch can still show the previous value
  // while it evaluates the paste, including in the folded dynamics bar.
  const bar = document.querySelector("#dynamics");
  const value = document.querySelector(bar ? ".program-value .value" : ".result");
  const status = (bar || value)?.classList;
  return status?.contains("ok") && !status.contains("running") &&
    // Code.view keeps the last line box with one final U+200B.
    value?.innerText.replace(/\u200b\s*$/, "").trim() === "0";
}

async function turn(url, target, program, round) {
  const { chromium } = require("playwright-core");
  const browser = await chromium.launch({
    executablePath: process.env.CHROMIUM || "/usr/bin/chromium",
    args: ["--disable-dev-shm-usage", "--js-flags=--stack-size=16384"],
  });
  try {
    const page = await browser.newPage({
      permissions: ["clipboard-read", "clipboard-write"],
    });
    await page.addInitScript(observeKeys);
    await page.goto(url);
    await page.locator(".mode-name select").selectOption("Scratch");
    await page.locator("#page").focus();
    await frames(page);
    await page.locator(".code-editor").first().click({position: {x: 50, y: 10}});
    await page.keyboard.press("Control+a");
    await frames(page);
    await page.evaluate((text) => navigator.clipboard.writeText(text), program);
    await page.keyboard.press("Control+v");
    const token = page.getByText(target, {exact: true}).first();
    await token.waitFor({timeout: 90000});
    await page.waitForFunction(settledZero, null, {timeout: 90000});
    const chunks = await page.locator(".code-chunk").count();
    const load = loadavg()[0];
    if (actions) return {chunks, load, keys: await edits(page, target, round)};
    await clickAfter(page, target);
    const keys = [];
    for (let i = 1; i <= 10; i++) {
      keys.push(await press(page, "1", target + "1".repeat(i)));
    }
    await page.getByText(target + "1".repeat(10), {exact: true}).first().waitFor();
    return { chunks, load, keys };
  } finally {
    await browser.close();
  }
}

async function main() {
  if (!shapes.length) {
    throw Error("usage: typing.js [--actions] BUNDLE BASE_URL HEAD_URL SIZE SHAPE...");
  }
  for (const shape of shapes) {
    const mode = actions ? "--actions" : "--typing";
    const sample = execFileSync(process.execPath, [bundle, mode, shape, size],
                                {encoding: "utf8"});
    const split = sample.indexOf("\n");
    const target = sample.slice(0, split);
    const program = sample.slice(split + 1);
    for (let round = 1; round <= 5; round++) {
      const pair = actions && round % 2 === 0 ? [head, base] : [base, head];
      for (const url of pair) {
        const data = await turn(url, target, program, round);
        console.log(JSON.stringify({shape, size, round, url, ...data}));
      }
    }
  }
}

if (require.main === module) {
  main().catch((error) => {
    console.error(error);
    process.exitCode = 1;
  });
}

module.exports = { settledZero };
