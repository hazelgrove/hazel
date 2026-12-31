// Run with Playwright and Chromium installed, against a running Hazel server.
const { chromium } = require("playwright");
const assert = require("node:assert/strict");

async function smoke(browser) {
  const page = await browser.newPage({viewport: {width: 1600, height: 950}});
  const errors = [];
  page.on("pageerror", error => errors.push(error.message));
  page.setDefaultTimeout(90000);
  const base = process.argv[2] || "http://127.0.0.1:8920/";
  // Compare rendered pixels independently of scrolling and control overlays.
  await page.addInitScript(() => {
    // Check the JIT's actual graph independently of the visible caption.
    window.specimens = [];
    Object.defineProperty(window, "hazelInstallSurface", {
      configurable:true,
      set(install) {
        Object.defineProperty(window, "hazelInstallSurface", {
          configurable:true, writable:true,
          value:(ticket, respond) => install(ticket, event => {
            if (event.c === "Camera") window.firstCamera ??= () => respond(event);
            const reply = respond(event);
            // A cursor move samples the symbol and both ends of its wire
            // together, even when an earlier animation was interrupted.
            if (event.c === "Animate" && reply.v.again && !window.checkedWires) {
              let roots = 0, wires = 0;
              for (let p = reply.v.enter; p; p = p.t) {
                const {pose,wire} = p.h;
                if (!wire) { roots++; continue; }
                if (wire.t || wire.h.finish.x !== pose.x || wire.h.finish.y !== pose.y)
                  throw Error("wire detached from " + p.h.id);
                wires++;
              }
              window.checkedWires = roots === 1 && wires > 0;
            }
            if (event.c === "Build") {
              const scene = reply.v;
              let leaves = 0, roots = 0;
              const depths = new Map([[scene.origin.id, 0]]);
              for (let p = scene.strokes; p; p = p.t) {
                const {node,parent} = p.h;
                if (Math.abs(depths.get(parent) - node.depth) !== 1 || depths.has(node.id))
                  throw Error("Invalid node " + node.id);
                depths.set(node.id, node.depth);
                if (node.kind === "Leaf") leaves++;
                if (node.kind === "Root tip") roots++;
              }
              window.specimens.push([leaves, roots]);
            }
            return reply;
          })
        });
      }
    });
    const get = HTMLCanvasElement.prototype.getContext;
    HTMLCanvasElement.prototype.getContext = function(type, options) {
      return get.call(this, type, type === "webgl2" ? {...options, preserveDrawingBuffer:true} : options);
    };
  });
  await page.goto(new URL("part9b.html", base).href);
  const panel = page.locator(".tree-study").first();
  const canvas = panel.locator("canvas");
  await canvas.waitFor();
  await panel.getByText("137 leaves · 822 root tips", { exact: true }).waitFor();
  const result = text => page.locator(".cell-result .result.ok").filter({hasText:text}).waitFor({timeout:10000});
  await result(/rpm\s*=\s*2/);
  const specimens = () => page.evaluate(() => window.specimens);
  const initial = await specimens();
  assert.deepEqual(initial.at(-1), [137,822]);
  const original = await canvas.elementHandle();
  const click = async name => {
    await panel.getByRole("button", { name, exact: true }).click();
    assert.ok(await original.evaluate(node => node.isConnected), "camera remounted");
  };
  const frame = async () => {
    await page.mouse.move(0, 0);
    await page.waitForTimeout(350);
    return snapshot();
  };
  const snapshot = async () => Buffer.from(await canvas.evaluate(c => c.toDataURL()));

  // Change the same flags that Hazel's Colors slide publishes.
  const palettes = await panel.locator("hazel-tree").evaluate(host => {
    const section = host.shadowRoot.querySelector("section");
    const base = section.querySelector('[aria-pressed="true"] .glyph');
    const root = document.documentElement;
    const saved = root.getAttribute("style");
    try {
      return ["light","dark"].flatMap(mode => ["normal","high"].map(contrast => {
        root.style.setProperty("--hazel-color-scheme",mode);
        root.style.setProperty("--hazel-contrast",contrast);
        return [getComputedStyle(host).backgroundImage, getComputedStyle(section).backgroundColor,
          getComputedStyle(section).color, getComputedStyle(base).fill];
      }));
    } finally {
      if (saved === null) root.removeAttribute("style");
      else root.setAttribute("style",saved);
    }
  });
  for (const i of [0,1,2,3]) assert.equal(new Set(palettes.map(p => p[i])).size,4);
  await click("FS");
  await page.waitForFunction(() => document.fullscreenElement?.classList.contains("tree-study"), null, {timeout: 8000});
  const diagram = panel.locator("section");
  await diagram.focus();
  await page.keyboard.press("ArrowUp");
  await panel.locator('[aria-pressed=true][data-id="B1"]').waitFor();
  await page.keyboard.press("ArrowDown");
  await panel.locator('[aria-pressed=true][data-id="base"]').waitFor();
  assert.ok(await page.evaluate(() => !!document.fullscreenElement));
  await click("FS");
  await page.waitForFunction(() => !document.fullscreenElement, null, {timeout: 8000});
  await click("Pause orbit");
  await panel.getByText("Start orbit").waitFor();
  await click("Reset camera");
  const { width, height } = await canvas.boundingBox();
  const pick = async (x, y, id) => {
    await canvas.click({ position: { x: width * x, y: height * y } });
    await panel.locator('[data-id="' + id + '"][aria-pressed="true"]').waitFor({timeout: 6000});
  };
  // In the reset pose these targets are many hops apart. Each takes one click.
  await pick(0.495, 0.112, "N693");
  await result(/focus\s*=\s*"N693"/);
  const traced = await frame();
  await click("Hide path");
  await result(/trace\s*=\s*false/);
  assert.ok(!traced.equals(await frame()), "path remained visible");
  await click("Show path");
  assert.ok(traced.equals(await frame()), "path did not return");
  await pick(0.50, 0.54, "B1");
  await pick(0.55, 0.74, "N3210");
  await pick(0.02, 0.03, "N3210");
  await click("Trunk base");
  let before = await frame();
  assert.ok(before.equals(await frame()), "camera still moving while paused");
  const focus = async id => {
    await panel.locator('[data-id="' + id + '"]').click();
    await panel.locator('[data-id="' + id + '"][aria-pressed="true"]').waitFor({timeout: 6000});
  };
  const settled = () => panel.locator('svg[aria-label="Tree navigation"]:not([data-moving])').waitFor();
  await settled();
  for (const hover of [
    () => canvas.hover({position:{x:width * .495, y:height * .112}}),
    () => panel.locator('[data-id="N1"]').hover()
  ]) {
    await hover();
    await page.waitForTimeout(250);
    assert.ok(!(await snapshot()).equals(before), "hover preview missing");
    assert.equal(await panel.locator('[aria-pressed=true]').getAttribute("data-id"), "base");
    assert.ok(before.equals(await frame()), "hover changed selection or camera");
  }
  await focus("base");
  const arrows = async (keys, expected) => {
    await page.keyboard.press(keys);
    await panel.locator('[data-id="' + expected + '"][aria-pressed=true]').waitFor({timeout: 6000});
  };
  await panel.locator('[data-id="B1"]').evaluate(el => {
    const root = el.getRootNode();
    window.samples = [];
    const sample = () => {
      const g = root.querySelector('[data-id="B1"]');
      if (!g) return;
      const {a,f} = g.getCTM();
      window.samples.push([a,f]);
      if (g.getAttribute("aria-pressed") !== "true" || g.closest("[data-moving]")) requestAnimationFrame(sample);
    };
    sample();
  });
  await arrows("ArrowUp", "B1");
  await settled();
  assert.ok(await page.evaluate(() => window.checkedWires), "missing animated wire batch");
  const samples = await page.evaluate(() => window.samples);
  assert.ok(samples.some(([scale,y]) => scale < samples[0][0] && y > samples[0][1] && y < samples.at(-1)[1]),
    "branch did not move and zoom continuously");

  await arrows("ArrowUp", "N1");
  await arrows("ArrowLeft+ArrowUp", "B32");
  await arrows("ArrowDown", "N1");
  await arrows("ArrowUp+ArrowRight", "B2");
  await arrows("ArrowDown", "N1");
  await arrows("ArrowDown", "B1");
  await arrows("ArrowDown", "base");
  await arrows("ArrowDown+ArrowLeft", "B48");
  await arrows("ArrowUp", "base");
  await arrows("ArrowRight+ArrowDown", "B59");
  await arrows("ArrowUp", "base");
  for (const [id, depth] of [["base", "0"], ["N1", "+1"], ["N48", "-1"]]) {
    const label = await panel.locator('[data-id="' + id + '"] text').allTextContents();
    assert.equal(label.join(" "), id + " " + depth);
  }
  await focus("B1");
  assert.ok(!before.equals(await frame()), "branch highlight missing");
  await focus("N1");
  await panel.getByTitle("More levels up").click();
  await panel.getByText("Up 3", {exact: true}).waitFor();
  await panel.getByTitle("Fewer levels down").click();
  await panel.getByText("Down 1", {exact: true}).waitFor();
  assert.equal(await panel.locator('[aria-pressed="true"]').getAttribute("data-id"), "N1");
  await click("Trunk base");
  await focus("B48");
  await focus("N48");
  await click("Trunk base");
  await settled();
  assert.ok(before.equals(await frame()), "diagram navigation changed the camera");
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
    assert.equal(await panel.locator('[aria-pressed="true"]').getAttribute("data-id"), "base");
    before = after;
  }
  await click("Faster");
  await panel.getByText("3 rpm").waitFor();
  await result(/rpm\s*=\s*3/);
  assert.ok(before.equals(await frame()), "speed edit moved the paused camera");
  await click("Reset camera");
  assert.ok(!before.equals(await frame()), "reset kept the displaced camera");
  await click("Start orbit");
  await click("Slower");
  await panel.locator('hazel-tree[data-rpm="2"]').waitFor();
  assert.ok(!(await frame()).equals(await frame()), "orbit did not resume");

  assert.deepEqual(await specimens(), initial, "control rebuilt tree geometry");
  // Edit the first 137 (leaf_count) in Scratch, leaving the seed alone.
  await click("Pause orbit");
  const count = page.getByText("137", { exact: true }).first();
  await count.scrollIntoViewIfNeeded();
  const box = await count.boundingBox();
  await page.mouse.click(box.x + box.width - 2, box.y + box.height / 2);
  await page.keyboard.press("Backspace");
  await page.keyboard.type("8");
  await panel.getByText("138 leaves · 828 root tips", { exact: true }).waitFor();
  assert.ok(await original.evaluate(node => node.isConnected), "edit remounted camera");
  assert.deepEqual((await specimens()).at(-1), [138,828]);
  // Edit the diagram inside Symbols, independently of the tree generator.
  const halo = panel.locator('[aria-pressed=true] circle[fill="var(--tree-halo)"]');
  assert.equal(await halo.getAttribute("r"), "18");
  const radius = page.getByText("18.", {exact:true}).first();
  await radius.scrollIntoViewIfNeeded();
  const bounds = await radius.boundingBox();
  await page.mouse.click(bounds.x + bounds.width * 0.66, bounds.y + bounds.height / 2);
  await page.keyboard.press("Backspace");
  await page.keyboard.type("9");
  await page.getByText("19.", {exact:true}).first().waitFor();
  await panel.locator('[aria-pressed=true] circle[r="19"]').waitFor();
  assert.ok(await original.evaluate(node => node.isConnected), "diagram edit remounted camera");
  // Replay the original installation after both live edits. Its saved
  // home pose must no longer be able to move the current camera.
  await panel.scrollIntoViewIfNeeded();
  await canvas.hover();
  await page.mouse.wheel(0, -160);
  const displaced = await frame();
  await page.evaluate(() => window.firstCamera());
  assert.ok(displaced.equals(await frame()), "stale installation moved the camera");
  await click("Reset camera");
  assert.ok(!displaced.equals(await frame()), "current installation lost camera access");
  assert.deepEqual(errors, []);
  const stats = await page.evaluate(() => globalThis.hazelJit.counts);
  assert.ok(stats["view compiled"] >= 2 && stats["update compiled"] >= 5, JSON.stringify(stats));
  assert.ok(!stats["view on the interpreter"] && !stats["update on the interpreter"], JSON.stringify(stats));
}

(async () => {
  const browser = await chromium.launch({ args: ["--enable-unsafe-swiftshader"] });
  try {
    await smoke(browser);
  } finally {
    await browser.close();
  }
})();
