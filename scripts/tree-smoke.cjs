// Run with Playwright and Chromium installed, against a running Hazel server.
const { chromium } = require("playwright");
const assert = require("node:assert/strict");

async function smoke(browser) {
  const page = await browser.newPage();
  const base = process.argv[2] || "http://127.0.0.1:8919/";
  await page.goto(new URL("part9b.html", base).href);
  const panel = page.locator(".tree-study").first();
  const canvas = panel.locator("canvas");
  await canvas.waitFor();
  const original = await canvas.elementHandle();
  const click = async name => {
    await panel.getByText(name, { exact: true }).click();
    assert.ok(await original.evaluate(node => node.isConnected), "camera remounted");
  };
  const frame = async () => {
    await page.waitForTimeout(350);
    return canvas.screenshot();
  };

  await click("Pause orbit");
  await panel.getByText("Start orbit").waitFor();
  let before = await frame();
  assert.ok(before.equals(await frame()), "camera still moving while paused");
  for (const gesture of ["left", "right", "wheel"]) {
    await canvas.hover();
    if (gesture === "wheel") {
      await page.mouse.wheel(0, -160);
    } else {
      const { x, y, width, height } = await canvas.boundingBox();
      await page.mouse.down({ button: gesture });
      await page.mouse.move(x + width * 0.7, y + height * 0.35, { steps: 5 });
      await page.mouse.up({ button: gesture });
    }
    const after = await frame();
    assert.ok(!before.equals(after), gesture + " did not move the camera");
    before = after;
  }
  await click("Faster");
  await panel.getByText("3 rpm").waitFor();
  assert.ok(before.equals(await frame()), "speed edit moved the paused camera");
  await click("Reset camera");
  assert.ok(!before.equals(await frame()), "reset kept the displaced camera");
  await click("Start orbit");
  await click("Slower");
  await panel.locator('hazel-tree[data-rpm="2"]').waitFor();
  assert.ok(!(await frame()).equals(await frame()), "orbit did not resume");
}

(async () => {
  const browser = await chromium.launch({ args: ["--enable-unsafe-swiftshader"] });
  try {
    await smoke(browser);
  } finally {
    await browser.close();
  }
})();
