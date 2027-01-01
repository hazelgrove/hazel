// Run via `make test-browser` or `node test/fold_browser.js [PART...]`.
// Uses the actual import order and both shapes produced by FoldProj.view.
"use strict";
const assert = require("node:assert/strict");
const path = require("node:path");
const { launchBrowser } = require("./run_browser.js");

async function check(page) {
  await page.goto(require("node:url").pathToFileURL(__filename).href);
  await page.setContent(`<div class="projectors"><div class="base">
    <div class="projector fold"><div>A<div class="hover-view">preview</div></div></div>
    <div class="projector fold" style="left:100px"><label class="fold-always-render">
      <input type="checkbox" class="fold-toggle-checkbox">B
      <div class="hover-view always-render">preview</div>
    </label></div>
    <div class="projector fold" style="left:200px"><div>C</div></div>
    <div class="projector" style="left:300px">D</div>
  </div></div>`);
  for (const file of ["variables.css", "projectors/proj-base.css"])
    await page.addStyleTag({url: require("node:url").pathToFileURL(
      path.resolve(__dirname, "../src/web/www/style", file)).href});
  const levels = () => page.locator(".projector").evaluateAll(nodes =>
    nodes.map(n => Number(getComputedStyle(n).zIndex)));
  const [expanded, hidden, closed, base] = await levels();
  assert(expanded > closed, "expanded preview above later closed fold");
  assert.equal(closed, base);
  assert.equal(hidden, base);
  const label = page.locator("label");
  await label.hover();
  assert((await levels())[1] < expanded, "hidden preview stays below open one");
  await label.click();
  assert((await levels())[1] > expanded, "hovered checkbox preview wins");
  await page.locator(".projector").first().hover();
  const [hover, checked] = await levels();
  assert(hover > checked && checked > closed, "hovered first preview wins");
}

const PARTS = [
  {name: "check", run: check},
];

function selectParts(names) {
  if (!names.length) return PARTS;
  const byName = new Map(PARTS.map(p => [p.name, p]));
  const unknown = names.filter(n => !byName.has(n));
  if (unknown.length) {
    throw new Error("Unknown part(s): " + unknown.join(", ") +
      ". Available: " + PARTS.map(p => p.name).join(", "));
  }
  return names.map(n => byName.get(n));
}

async function main() {
  const args = process.argv.slice(2);
  if (args.includes("--list")) {
    console.log(PARTS.map(p => p.name).join("\n"));
    return;
  }
  const selected = selectParts(args);
  const browser = await launchBrowser();
  const failures = [];
  try {
    for (const part of selected) {
      const context = await browser.newContext();
      try {
        await part.run(await context.newPage());
        console.log("PASS", part.name);
      } catch (e) {
        const message = e.message || String(e);
        failures.push({name: part.name, message});
        console.error("FAIL", part.name + ":", message);
      } finally {
        await context.close();
      }
    }
  } finally {
    await browser.close();
  }
  if (failures.length) {
    console.error("\nFailed (" + failures.length + "):");
    for (const f of failures) console.error("  - " + f.name + ": " + f.message);
    process.exitCode = 1;
  }
}

module.exports = { PARTS };

if (require.main === module) {
  main().catch(e => { console.error(e); process.exitCode = 1; });
}
