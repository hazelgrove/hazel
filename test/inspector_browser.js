// Run with playwright-core and Chromium against a local release build.
// node test/inspector_browser.js URL
"use strict";
const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");
const { code, scratch, settle, focus } = require("./layout_browser");

async function longMessage(page, panel) {
  const fields = Array.from({length: 12}, (_, i) => "let x" + i + " = " + i);
  await scratch(page, "module Registry = { " + fields.join("; ") + " } in Registry.absent", "absent");
  await focus(page, "absent");
  const source = await code(page).innerText();
  assert.match(await page.locator("#bottom-bar").innerText(), /7 more/);
  await page.locator("#details-toggle").press("Enter");
  await settle(page);
  const text = await panel.innerText();
  for (let i = 0; i < fields.length; i++) assert.match(text, new RegExp("\\bx" + i + "\\b"));
  await focus(page, "Registry", -1);
  assert.doesNotMatch(await panel.innerText(), /absent/);
  const more = panel.getByRole("button", {name: /more members/});
  await more.press("Space");
  await settle(page);
  assert.match(await panel.innerText(), /x11/);
  const grip = panel.getByRole("separator");
  const initial = (await panel.boundingBox()).height;
  await grip.press("ArrowUp");
  await settle(page);
  assert.equal((await panel.boundingBox()).height, initial + 24);
  await grip.press("Escape");
  await settle(page);
  assert.equal(await panel.count(), 0);
  assert.equal(await code(page).innerText(), source);
}

// A tail bound by the pattern has an unrolled type in statics (#2627).
// The declaration supplies its name. Only activating that name shows a body.
async function recursiveName(page, panel) {
  await scratch(page,
    "type List = + Nil + Cons(Int, List) in case Cons(1, Nil) | Cons(_, rest) => rest | Nil => Nil end", "rest");
  await focus(page, "rest", -1);
  const bar = await page.locator("#bottom-bar").innerText();
  assert.match(bar, /List/);
  assert.doesNotMatch(bar, /Cons|rec /);
  await page.locator("#details-toggle").press("Enter");
  await settle(page);
  const name = panel.locator(".definition-name").first();
  assert.equal(await name.innerText(), "List");
  assert.doesNotMatch(await panel.innerText(), /Cons/);
  await name.press("Enter");
  await settle(page);
  assert.equal((await panel.innerText()).match(/Cons/g)?.length, 1);
  await name.press("Space");
  await settle(page);
  assert.doesNotMatch(await panel.innerText(), /Cons/);
  await name.press("Escape");
  await settle(page);
  assert.equal(await panel.count(), 0);
}

// A fold's hidden errors have the same count in the bar and in details.
async function hiddenErrors(page, panel) {
  await scratch(page, '(1 + "s", 2 + "t")', "1");
  await page.keyboard.press("Control+a");
  await settle(page);
  await page.keyboard.press("Alt+f");
  await settle(page);
  const count = await page.locator("#bottom-bar .hidden-errors").innerText();
  assert.equal(count, "2 hidden errors");
  await page.locator("#details-toggle").click();
  await settle(page);
  assert.equal(await panel.locator(".hidden-errors").innerText(), count);
  await panel.getByRole("separator").press("Escape");
  await settle(page);
}

async function searchScope(page, panel) {
  await scratch(page,
    "module Units = { module Length = { let km = 1000; let mile = 1609 } } in let n = Units.Length.km in n", "n");
  await focus(page, "n", -1);
  await page.locator("#context-toggle").click();
  await settle(page);
  const field = panel.getByRole("searchbox");
  await field.fill("kM");
  await settle(page);
  const text = await panel.innerText();
  assert.match(text, /Units[\s\S]*Length[\s\S]*km/);
  assert.doesNotMatch(text, /mile/);
  await field.fill("json");
  await settle(page);
  assert.match(await panel.innerText(), /Prelude[\s\S]*type JSON/);
  await field.fill("");
  await settle(page);
  assert.doesNotMatch(await panel.innerText(), /type JSON/);
  await page.locator("#details-toggle").click();
  await settle(page);
  assert.equal(await field.count(), 0);
  assert.match(await panel.innerText(), /Int/);
}

async function main(url) {
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM || "/usr/bin/chromium"});
  try {
    const page = await browser.newPage({viewport: {width: 820, height: 800},
      permissions: ["clipboard-read","clipboard-write"]});
    const errors = [];
    page.on("pageerror", e => errors.push(e.message));
    await page.goto(url);
    await page.locator(".mode-name select").waitFor();
    const panel = page.locator("#ci-expanded");
    await longMessage(page, panel);
    await recursiveName(page, panel);
    await hiddenErrors(page, panel);
    await searchScope(page, panel);
    assert.deepEqual(errors, []);
  } finally {
    await browser.close();
  }
}

main(process.argv[2]).catch(e => { console.error(e); process.exitCode = 1; });
