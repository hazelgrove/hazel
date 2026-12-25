// Browser regression test for Main's startup and page-leave effects.
// With playwright-core available, run against a locally served src/web/www
// build with CHROMIUM=/path/to/chromium node test/share_link.cjs http://.../
const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");

async function test(page, base) {
  const link = name => base + "?name=" + name + "&share=17";
  const code = page.locator(".code-editor.selected");
  const shown = async name => {
    await page.waitForFunction(name =>
      Array.from(document.querySelectorAll("option:checked")).some(o => o.text === name),
      name);
    await code.waitFor();
    return (await code.innerText()).replace(/\u200b/g, "");
  };

  // Fail only the first evaluation, after the initial render without dynamics.
  // Decide at navigation time, even if Hazel clears the address too early.
  await page.addInitScript(() => {
    if (new URLSearchParams(location.search).get("name") === "Crash") {
      const post = Worker.prototype.postMessage;
      Worker.prototype.postMessage = function () {
        Worker.prototype.postMessage = post;
        if (document.querySelector(".code-editor")) throw Error("first evaluation");
        throw Error("no first render");
      };
    }
  });

  // Another startup action can request evaluation before Start. Separately
  // check that Start reaches Hazel's action log before the linked slide
  // reaches its store.
  await page.addInitScript(() => {
    if (new URLSearchParams(location.search).get("name") !== "Initial") return;
    const writes = window.writes = [];
    for (const method of ["add", "put"]) {
      const write = IDBObjectStore.prototype[method];
      IDBObjectStore.prototype[method] = function (value, key) {
        if (this.name === "log" && / Start\)$/.test(value)) writes.push("Start");
        if (key === "scratch:Initial") writes.push("save");
        return write.apply(this, arguments);
      };
    }
  });
  await page.goto(link("Initial"));
  await page.waitForFunction(() => window.writes.includes("save") && window.writes.includes("Start"));
  assert.deepEqual(await page.evaluate(() => window.writes.slice(0, 2)), ["Start", "save"]);
  await page.waitForURL(base);
  await page.reload();
  assert.equal(await shown("Initial"), "17");

  await page.goto(link("Edit"));
  assert.equal(await shown("Edit"), "17");
  await code.click();
  let saved = false;
  page.on("console", message => {
    if (message.text() === "Saving...") saved = true;
  });
  await page.keyboard.press("9");
  await page.waitForFunction(() =>
    document.querySelector(".code-editor.selected")?.innerText.includes("9"));
  const edited = await shown("Edit");
  assert.equal(saved, false, "edit must be tested before autosave");
  await page.reload();
  assert.equal(await shown("Edit"), edited);
  assert.equal(page.url(), base);
  console.log("Immediate reload and first edit passed", edited);

  const state = await page.evaluate(() => history.state);
  await page.locator(".nut-icon").first().hover();
  await page.locator('[title="File"]').hover();
  await page.locator("#top-bar").getByText("Copy Link to Current Scratchpad", { exact: true }).click();
  await page.getByText("Link copied", { exact: true }).waitFor();
  const copied = new URL(await page.evaluate(() => navigator.clipboard.readText()));
  assert.equal(copied.searchParams.get("share"), edited);
  assert.equal(page.url(), base);
  assert.deepEqual(await page.evaluate(() => history.state), state);
  await page.mouse.move(0, 300);

  const mode = page.locator(".mode-name select");
  await mode.selectOption("Documentation");
  await page.locator('option:text-is("Edit")').waitFor({ state: "detached" });
  await mode.selectOption("Scratch");
  assert.equal(await shown("Edit"), edited);
  await page.goto(link("Second"));
  await page.waitForURL(base);
  assert.equal(await shown("Second"), "17");
  await page.goBack();
  assert.equal(page.url(), base);
  assert.equal(await shown("Second"), "17");
  console.log("Mode switch, second link and Back passed");

  await page.goto(link("Edit"));
  assert.equal(await shown("Edit (2)"), "17");
  await page.goto(link("Edit"));
  assert.equal(await shown("Edit (2)"), "17");
  console.log("Repeated link after edit passed");

  await page.goto(link("Crash"));
  await page.locator(".hsod").getByText(/first evaluation/).waitFor();
  assert.equal(page.url(), link("Crash"));
  await page.goto(base);
  assert.equal(await shown("Edit (2)"), "17");
  assert.ok(!(await page.locator("option").allTextContents()).includes("Crash"));
  console.log("First evaluation crash passed");
}

(async () => {
  const browser = await chromium.launch({ executablePath: process.env.CHROMIUM });
  try {
    const page = await browser.newPage({
      permissions: ["clipboard-read", "clipboard-write"],
    });
    page.setDefaultTimeout(15000);
    await test(page, process.argv[2]);
  } finally {
    await browser.close();
  }
})();
