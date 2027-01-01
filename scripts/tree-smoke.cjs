// Run with Playwright and the selected browser installed, against a running Hazel server.
const { chromium, firefox } = require("playwright");
const assert = require("node:assert/strict");
const firstView = require("./tree-first-view.cjs");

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
    let tree, start;
    Object.defineProperty(window, "hazelLoadSurface", {
      configurable:true,
      set(load) {
        Object.defineProperty(window, "hazelLoadSurface", {
          configurable:true, writable:true,
          value:async (...config) => {
            const mount = await load(...config);
            return (...args) => {
              const view = mount(...args);
              const configure = view.configure;
              const bindings = view.bindings;
              let observe;
              view.bindings = () => {
                const devices = bindings();
                // The compiled driver must grant actual JS booleans. OCaml
                // true crosses Unsafe.inject as 1 and fails the JIT check.
                window.retryEvents ??= devices.retryEvents;
                devices.observePhase = observe;
                return devices;
              };
              view.configure = respond => {
                let state;
                observe = (event, reply) => {
                  if (event.c === "Camera") {
                    window.firstCamera ??= () => respond(event);
                    if (reply.c !== "Loaded" || reply.v.h !== event.v.after || reply.v.t)
                      throw Error("Lost home pose");
                    if (state.work) throw Error("Camera initialized before the final stroke");
                    window.specimens.push([state.leaves, state.roots]);
                    state = undefined;
                    return;
                  }
                  if (event.c === "Build") {
                    if (reply.v.c !== "Tessellate") throw Error("Missing initial work");
                    state = {work:reply.v.v.work, depths:new Map([["base",0]]), turns:0, leaves:0, roots:0};
                  }
                  if (event.c === "Tessellate") {
                    if (event.v.work !== state.work) throw Error("Unexpected work item");
                    const {turn,strokes} = state.work;
                    const {node,parent,path} = strokes.h;
                    if (path.c === "Stem") state.turns++;
                    if (turn !== state.turns - 1 || state.turns > 12) throw Error("Unexpected whorl " + turn);
                    if (Math.abs(state.depths.get(parent) - node.depth) !== 1 || state.depths.has(node.id))
                      throw Error("Invalid node " + node.id);
                    state.depths.set(node.id, node.depth);
                    if (node.kind === "Leaf") state.leaves++;
                    if (node.kind === "Root tip") state.roots++;
                    if (reply.v.c === "Tessellate") {
                      const next = reply.v.v.work;
                      if (strokes.t ? next.strokes !== strokes.t : next.turn !== turn + 1)
                        throw Error("Skipped or reordered strokes in whorl " + turn);
                      state.work = next;
                    } else {
                      if (reply.v.c !== "Appearance" || strokes.t || state.turns !== 12)
                        throw Error("Incomplete tree");
                      state.work = undefined;
                    }
                  }
                };
                return configure(event => {
                  // Hazel records the first frame's timestamp. Hold subsequent
                  // frames halfway through the motion until the next key arrives.
                  const prior = tree;
                  const halfway = window.holdFrame && event.c === "Tick" && start !== undefined;
                  if (halfway) event.v.now = start + 180;
                  const reply = respond(event);
                  const opened = event.c === "Sync" && reply.c === "Poses";
                  if (opened) {
                    tree = reply.v.tree;
                    start = window.holdFrame ? event.v.now : undefined;
                  }
                  if (window.holdFrame && opened) {
                    const parents = tree => {
                      const map = new Map();
                      function visit(xs, parent) {
                        for (let p = xs; p; p = p.t) {
                          const {id, children} = p.h.v;
                          map.set(id, parent);
                          visit(children, id);
                        }
                      }
                      visit(tree);
                      return map;
                    };
                    window.parents = {enter:parents(tree), leave:parents(prior)};
                    if (window.midpoint) {
                      let shared = 0;
                      for (let p = reply.v.enter; p; p = p.t) {
                        const old = window.midpoint.get(p.h.id);
                        if (!old) continue;
                        for (const key of ["x","y","size","opacity"])
                          if (p.h.tween.start[key] !== old[key]) throw Error("jump at " + p.h.id + "." + key);
                        shared++;
                      }
                      window.shared = shared;
                    }
                  }
                  const sample = halfway && reply.v.samples?.h;
                  if (sample?.again) {
                    const poses = new Map();
                    for (let p = sample.enter; p; p = p.t) poses.set(p.h.id, p.h.pose);
                    window.midpoint = new Map(poses);
                    // A departing wire may still have one live endpoint.
                    for (let p = sample.leave; p; p = p.t)
                      if (p.h.symbol) poses.set(p.h.id, p.h.pose);
                    for (const side of ["enter","leave"]) {
                      for (let p = sample[side]; p; p = p.t) {
                        const {id,wire} = p.h;
                        const parent = window.parents[side].get(id);
                        if (!parent && !wire) continue;
                        const at = (point, pose) => pose && point.x === pose.x && point.y === pose.y;
                        if (!wire || wire.t || !at(wire.h.start, poses.get(parent)) || !at(wire.h.finish, poses.get(id)))
                          throw Error(side + " wire detached from " + parent + " -> " + id);
                        window.checkedWires[side]++;
                      }
                    }
                  }
                  return reply;
                });
              };
              return view;
            };
          }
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
  assert(await panel.evaluate(firstView), "Tree opened outside the viewport");
  const specimens = () => page.evaluate(() => window.specimens);
  const initial = await specimens();
  const grants = await page.evaluate(() => window.retryEvents);
  for (const tag of ["Build", "Sync", "Tick"])
    assert.equal(grants?.[tag], true, tag + " cannot retry a stalled phase");
  assert.deepEqual(initial.at(-1), [137,822]);
  // The slide supplies the button labels, visible curves and separate
  // transparent pick paths. Both paths must follow the same curve.
  const baseNode = panel.locator('g[data-id="base"]');
  assert.equal(await baseNode.locator("title").textContent(), await baseNode.getAttribute("aria-label"));
  assert.equal(await panel.locator("svg line").getAttribute("stroke-dasharray"), "4 5");
  const paths = await panel.locator("svg path[data-pick]").evaluateAll(hits =>
    hits.map(hit => [hit.dataset.pick, hit.getAttribute("stroke-width"),
      hit.getAttribute("d"), hit.previousElementSibling.getAttribute("d")]));
  assert.ok(paths.length > 0);
  for (const [branch, width, hit, visible] of paths) {
    assert.match(branch, /^B[0-9]+$/);
    assert.equal(width, "10");
    assert.ok(hit && hit === visible);
  }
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
    const section = host.querySelector("section");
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
  await page.evaluate(() => {
    window.checkedWires = {enter:0, leave:0};
    window.holdFrame = true;
  });
  await page.keyboard.press("ArrowUp");
  await panel.locator('[aria-pressed=true][data-id="B1"]').waitFor();
  await page.waitForFunction(() => window.midpoint?.size > 1);
  await page.keyboard.press("ArrowDown");
  await panel.locator('[aria-pressed=true][data-id="base"]').waitFor();
  const interrupted = await page.evaluate(() => {
    window.holdFrame = false;
    return {shared:window.shared, ...window.checkedWires};
  });
  assert.ok(interrupted.shared > 1, "no shared symbols on interruption");
  assert.ok(interrupted.enter > 0 && interrupted.leave > 0, "missing animated wire batch");
  await diagram.locator("svg:not([data-moving])").waitFor();
  assert.equal(await diagram.locator('g[aria-hidden=true]').count(), 0);
  // A focused SVG item consumes activation and leaves arrow navigation available.
  await diagram.locator('g[data-id="B1"]').press("Space");
  await panel.locator('[aria-pressed=true][data-id="B1"]').waitFor();
  await diagram.locator('g[data-id="base"]').press("Enter");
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
  const settled = () => panel.locator('svg[aria-label="Tree navigation"]:not([data-moving])').waitFor();
  const focus = async id => {
    await settled();
    await panel.locator('[data-id="' + id + '"]').click();
    await panel.locator('[data-id="' + id + '"][aria-pressed="true"]').waitFor({timeout: 6000});
  };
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
  assert.match(await diagram.locator("header span").textContent(), /^B48\s/);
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
  // Wait for the new selection before checking whether its animation has settled.
  await panel.locator('[data-id="base"][aria-pressed="true"]').waitFor({timeout: 6000});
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

// Firefox can defer window load while a font used in the document is
// outstanding. Hold that response until the editor produces a result.
async function delayedFont(browser) {
  const page = await browser.newPage({viewport: {width: 1366, height: 768}});
  const base = process.argv[2] || "http://127.0.0.1:8920/";
  let requested = false, release;
  const ready = new Promise(resolve => { release = resolve; });
  await page.route("**/SourceCodePro-Regular.otf.woff2", async route => {
    requested = true;
    await ready;
    await route.continue();
  });
  try {
    await page.goto(new URL("part9b.html", base).href, {waitUntil:"domcontentloaded"});
    await page.locator(".cell-result .result.ok").filter({hasText:/rpm\s*=\s*2/})
      .waitFor({timeout:60000});
    assert(requested, "The code font request was never intercepted");
  } finally {
    release();
  }
  const panel = page.locator(".tree-study").first();
  assert(await panel.evaluate(firstView), "Loading the code font displaced the Tree");
  await page.close();
}

// Simulate a saved selection whose branch was removed by a source edit.
async function recovery(browser) {
  const page = await browser.newPage({viewport:{width:1600,height:950}, reducedMotion:"reduce"});
  page.setDefaultTimeout(90000);
  const base = process.argv[2] || "http://127.0.0.1:8920/";
  const errors = [];
  page.on("pageerror", error => errors.push(error.message));
  await page.route("**/tree.hz", async route => {
    const response = await route.fetch();
    const source = await response.text();
    const body = source.replace(/("part9b-tree", [^\n]*focus = )"base"/, '$1"deleted"');
    assert.notEqual(source, body);
    await route.fulfill({response, body});
  });
  await page.goto(new URL("part9b.html", base).href);
  const panel = page.locator("hazel-tree").first();
  const cursor = panel.locator('[aria-pressed="true"][data-id="base"]');
  await cursor.waitFor();
  assert.equal(await panel.getAttribute("data-focus"), "deleted");
  await cursor.click();
  await page.locator('hazel-tree[data-focus="base"]').first().waitFor();
  await page.locator(".cell-result .result.ok").filter({hasText:/focus\s*=\s*"base"/}).waitFor();
  assert.deepEqual(errors, []);
  await page.close();

  const unavailable = await browser.newPage({viewport:{width:1600,height:950}});
  unavailable.setDefaultTimeout(90000);
  unavailable.on("pageerror", error => errors.push(error.message));
  await unavailable.addInitScript(() => {
    const context = HTMLCanvasElement.prototype.getContext;
    HTMLCanvasElement.prototype.getContext = function(name, ...args) {
      return name === "webgl2" ? null : context.call(this, name, ...args);
    };
  });
  await unavailable.goto(new URL("part9b.html", base).href);
  const warning = unavailable.locator("hazel-tree aside").first();
  await warning.waitFor();
  assert.match(await warning.textContent(), /WebGL 2/);
  const link = warning.getByRole("link", {name:/current Tree slide/});
  assert.equal(await link.getAttribute("target"), "_blank");
  assert.equal(await link.evaluate(a => a.href), new URL("part9b.html",base).href);
  assert.deepEqual(errors, []);
  await unavailable.close();
}

(async () => {
  const delay = process.argv.includes("--delayed-font");
  const browser = delay ? await firefox.launch() : await chromium.launch({ args: ["--enable-unsafe-swiftshader"] });
  try {
    if (delay) await delayedFont(browser);
    else if (process.argv.includes("--recovery")) await recovery(browser);
    else await smoke(browser);
  } finally {
    await browser.close();
  }
})();
