const { chromium } = require("playwright");
const path = require("node:path");

async function capture(browser) {
  const page = await browser.newPage({viewport:{width:1440, height:850}, reducedMotion:"reduce"});
  const base = process.argv[2] || "http://127.0.0.1:8919/";
  await page.goto(new URL("part9b.html", base).href);
  const panel = page.locator(".tree-study").first();
  await panel.getByText("137 leaves · 822 root tips", {exact:true}).waitFor({timeout:90000});
  const button = name => panel.getByRole("button", {name,exact:true}).click();
  await button("Pause orbit");
  await button("FS");
  await page.waitForFunction(() => !!document.fullscreenElement);
  await button("Reset camera");
  const save = async mode => {
    await page.mouse.move(0,0);
    await page.evaluate(mode => {
      document.documentElement.style.setProperty("--hazel-color-scheme",mode);
    }, mode);
    await page.waitForFunction(() => document.querySelector("hazel-tree")?.shadowRoot
      .querySelector("svg:not([data-moving])"));
    await page.evaluate(() => document.fonts.ready);
    await page.waitForTimeout(650);
    await page.screenshot({path:path.join(__dirname,"../docs/images/tree-"+mode+".png")});
  };
  await save("light");
  await panel.locator("section").focus();
  for (const [keys,id] of [["ArrowUp","B1"],["ArrowUp","N1"],
    ["ArrowLeft+ArrowUp","B32"],["ArrowUp","N32"]]) {
    await page.keyboard.press(keys);
    await panel.locator('[aria-pressed=true][data-id="'+id+'"]').waitFor();
  }
  await save("dark");
}

(async () => {
  const browser = await chromium.launch({args:["--enable-unsafe-swiftshader"]});
  try { await capture(browser); }
  finally { await browser.close(); }
})();
