// Optional browser benchmark. See docs/performance.md for the two release builds.
"use strict";
const { execFileSync } = require("node:child_process");
const { loadavg } = require("node:os");
const { chromium } = require("playwright-core");

const [bundle, base, head, size, ...shapes] = process.argv.slice(2);
const frames = (page) => page.evaluate(() => new Promise((resolve) =>
  requestAnimationFrame(() => requestAnimationFrame(() => resolve()))));

// Timestamp the notification before searching it. A frame callback or
// reading innerText here would include work after the token change.
function observeKeys() {
  addEventListener("keydown", () => {
    if (!window.expectedToken) return;
    const start = performance.now();
    const observer = new MutationObserver((changes) => {
      const total = performance.now() - start;
      for (const change of changes) {
        for (const node of [change.target, ...change.addedNodes]) {
          if (node.nodeType === 3 && node.data === window.expectedToken ||
              node.nodeType === 1 && node.textContent.includes(window.expectedToken)) {
            observer.disconnect();
            window.keyTiming = { total };
            requestAnimationFrame(() => {
              window.keyTiming.next = performance.now() - start;
            });
            return;
          }
        }
      }
    });
    observer.observe(document.body, {
      characterData: true, childList: true, subtree: true,
    });
  }, true);
}

async function turn(url, target, program) {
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
    await page.waitForFunction(() => {
      // Every definition in EditorWork ends in 0. During a new run the
      // status and the value can both still show the previous result.
      const bar = document.querySelector("#dynamics");
      if (bar) {
        return bar.matches(".ok:not(.running)") &&
          document.querySelector(".program-value .value")?.innerText.trim() === "0";
      }
      return document.querySelector(".result:not(.pending)")?.innerText.includes("0");
    });
    await token.scrollIntoViewIfNeeded();
    const r = await token.boundingBox();
    await page.mouse.click(r.x + r.width - 1, r.y + r.height / 2);
    await frames(page);

    const chunks = await page.locator(".code-chunk").count();
    const load = loadavg()[0];
    const keys = [];
    for (let i = 1; i <= 10; i++) {
      await page.evaluate((needle) => {
        window.expectedToken = needle;
        window.keyTiming = null;
      }, target + "1".repeat(i));
      await page.keyboard.press("1");
      await page.waitForFunction(() => window.keyTiming);
      await frames(page);
      keys.push(await page.evaluate(() => window.keyTiming));
    }
    await page.getByText(target + "1".repeat(10), {exact: true}).first().waitFor();
    return { chunks, load, keys };
  } finally {
    await browser.close();
  }
}

async function main() {
  if (!shapes.length) {
    throw Error("usage: typing.js BUNDLE BASE_URL HEAD_URL SIZE SHAPE...");
  }
  for (const shape of shapes) {
    const sample = execFileSync(process.execPath, [bundle, "--typing", shape, size],
                                {encoding: "utf8"});
    const split = sample.indexOf("\n");
    const target = sample.slice(0, split);
    const program = sample.slice(split + 1);
    for (let round = 1; round <= 5; round++) {
      for (const url of [base, head]) {
        const data = await turn(url, target, program);
        console.log(JSON.stringify({shape, size, round, url, ...data}));
      }
    }
  }
}

main().catch((error) => {
  console.error(error);
  process.exitCode = 1;
});
