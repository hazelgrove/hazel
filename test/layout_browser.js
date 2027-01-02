// Run via `make test-browser`, or serve the release build(s) by hand and run:
//   node test/layout_browser.js URL [DEV_URL] [PART...]
//   node test/layout_browser.js --list
// Each part runs in a fresh browser context. Read positions only after counting layouts.
"use strict";
const assert = require("node:assert/strict");
const { launchBrowser, shortcut } = require("./run_browser.js");

const frames = page => page.evaluate(() => new Promise(resolve =>
  requestAnimationFrame(() => requestAnimationFrame(() => resolve()))));

// A focus-bar transition is a series of real layouts. Finish the preceding
// gesture before charging a layout to the next one. The caret blinks forever.
async function settle(page) {
  await frames(page);
  await page.evaluate(() => Promise.allSettled(document.getAnimations()
    .filter(a => Number.isFinite(a.effect.getComputedTiming().endTime) &&
      a.playState === "running").map(a => a.finished)));
  await frames(page);
}

// Count deliveries by paint opportunity. This leaves layout to Chromium.
// A second delivery to the same observer need not include the root.
function audit() {
  let frame = 0, observer = 0, measuring = 0;
  const seen = new WeakMap();
  function tick() { ++frame; requestAnimationFrame(tick); }
  requestAnimationFrame(tick);
  window.layout = {owner: 0, calls: [], outside: 0, displays: 0, bar: 0,
    duplicate: 0};
  // The old and new program can have the same value. Use the first reply
  // to distinguish a new evaluation from the idle cell before typing.
  layout.acknowledged = 0;
  const post = Worker.prototype.postMessage;
  Worker.prototype.postMessage = function(...args) {
    this.addEventListener("message", () => ++layout.acknowledged, {once: true});
    return post.apply(this, args);
  };
  window.ResizeObserver = class extends ResizeObserver {
    constructor(callback) {
      const id = ++observer;
      super((entries, self) => {
        if (entries.some(e => e.target === document.documentElement)) layout.owner = id;
        layout.calls.push([frame, id]);
        measuring = id;
        try { callback(entries, self); } finally { measuring = 0; }
      });
    }
  };
  function read(el, property) {
    const inPass = measuring !== 0 && measuring === layout.owner;
    if (layout.viewport && property === "bounds" &&
        (el.id === "main" || el.classList.contains("cull-scope"))) {
      layout.viewport.push([frame, inPass, el.id || "code"]);
    }
    if (el.id === "sample-focus-bar") {
      ++layout.bar;
    } else if (el.classList.contains("offside-wrapper")) {
      ++layout.displays;
    } else return;
    if (!inPass) ++layout.outside;
    if (seen.get(el) === frame) ++layout.duplicate;
    seen.set(el, frame);
  }
  const bounds = Element.prototype.getBoundingClientRect;
  Element.prototype.getBoundingClientRect = function() {
    read(this, "bounds");
    return bounds.call(this);
  };
  // Keep the measured properties in sync with Test_AfterLayout.counted.
  for (const key of ["clientHeight", "clientWidth", "clientLeft", "clientTop",
    "scrollHeight", "scrollWidth", "scrollLeft", "scrollTop",
    "offsetHeight", "offsetWidth", "offsetLeft", "offsetTop", "offsetParent"]) {
    const proto = key.startsWith("offset") ? HTMLElement.prototype : Element.prototype;
    const d = Object.getOwnPropertyDescriptor(proto, key);
    function size() {
      read(this, key);
      return d.get.call(this);
    }
    Object.defineProperty(proto, key, {...d, get: size});
  }
}

// A line number or a sample can have the same text as a source token.
const code = page => page.locator(".code-editor.selected > .code-container > .code").first();

async function scratch(page, source, token) {
  await page.locator(".mode-name select").selectOption("Scratch");
  await page.locator("#page").focus();
  await frames(page);
  await page.locator(".code-editor").first().click({position: {x: 50, y: 10}});
  // Switching modes may leave the editor unselected for a frame.
  // Let the click take effect before Select All.
  await page.locator(".code-editor.selected").first().waitFor();
  await frames(page);
  await page.keyboard.press(shortcut("a"));
  await frames(page);
  await page.evaluate(text => navigator.clipboard.writeText(text), source);
  await page.keyboard.press(shortcut("v"));
  await code(page).getByText(token, {exact: true}).first().waitFor();
  await settle(page);
  const pasted = await code(page).innerText();
  const tokens = text => text.replaceAll(/\s|\u200b/g, "");
  assert.equal(tokens(pasted), tokens(source), "Scratch contains only the requested program");
}

// A bare caret cannot supply a clipboard entry or a deletion for Cut.
async function emptyCopy(page) {
  await page.setViewportSize({width: 820, height: 400});
  await scratch(page, "678", "678");
  await page.keyboard.press("ArrowLeft");
  await page.keyboard.press("ArrowLeft");
  await frames(page);
  for (const key of [shortcut("c"), shortcut("x")]) {
    await page.keyboard.press(key);
    await frames(page);
    assert.equal(await page.evaluate(() => navigator.clipboard.readText()), "678", key + " keeps the clipboard");
    assert.equal(await code(page).getByText("678", {exact: true}).count(), 1, key + " keeps the code");
  }
}

async function focus(page, name, nth = 0) {
  const term = code(page).getByText(name, {exact: true}).nth(nth);
  await term.scrollIntoViewIfNeeded();
  const r = await term.boundingBox();
  await page.mouse.click(r.x + r.width - 1, r.y + r.height / 2);
  await settle(page);
}

async function probe(page, name, nth) {
  await focus(page, name, nth);
  await page.keyboard.press(shortcut("e"));
  const display = page.locator(".offside-wrapper .live-offside").first();
  await display.locator(".sample").first().waitFor();
  await settle(page);
  return display;
}

const position = page => page.evaluate(() => {
  const main = document.querySelector("#main");
  const caret = document.querySelector(".code-editor.selected #caret");
  const pane = main.getBoundingClientRect();
  const box = caret?.closest(".code-scroll");
  const rect = box?.getBoundingClientRect();
  const row = caret?.getBoundingClientRect();
  const sample = document.querySelector(".indicated-sample")?.getBoundingClientRect();
  const drawer = document.querySelector(".below-wrapper")?.getBoundingClientRect();
  return {
    top: main.scrollTop, left: box?.scrollLeft, y: row?.top,
    visible: !!row && row.height > 0 && row.top >= pane.top - 1 &&
      row.bottom <= pane.bottom + 1,
    sample: sample && sample.width > 0 && sample.left >= rect.left - 1 &&
      sample.right <= rect.right + 1 && sample.top >= pane.top - 1 &&
      sample.bottom <= pane.bottom + 1,
    drawer: drawer?.height, sampleX: sample?.left
  };
});

function near(actual, expected, label) {
  assert(Math.abs(actual - expected) <= 1, label + " was " + actual + ", expected " + expected);
}

async function harness(browser, url, check, counts = {}, scrolls = {}) {
  const context = await browser.newContext({
    permissions: ["clipboard-read", "clipboard-write"],
    viewport: {width: 820, height: 400},
  });
  const page = await context.newPage();
  page.setDefaultTimeout(15000);
  const errors = [];
  page.on("pageerror", e => errors.push(e.message));
  page.on("console", msg => {
    if (msg.type() === "error" && msg.text().includes("AfterLayout")) errors.push(msg.text());
  });
  await page.addInitScript(audit);
  await page.goto(url);
  const session = await context.newCDPSession(page);
  await session.send("Performance.enable");
  const total = async () => (await session.send("Performance.getMetrics")).metrics
    .find(m => m.name === "LayoutCount").value;
  async function key(group, name, evaluates = false) {
    const done = evaluates && await page.evaluate(() => layout.acknowledged);
    const before = await total();
    await page.keyboard.press(name);
    if (evaluates) {
      // The first message can be the liveness ping. Wait until this cell
      // has applied the result, then include the layouts of its rendering.
      await page.waitForFunction(n => layout.acknowledged > n &&
        document.querySelector(".code-editor.selected")?.closest(".cell")
          ?.querySelector(".cell-result .result.ok"), done);
    }
    await settle(page);
    (counts[group] ??= []).push(await total() - before);
    return position(page);
  }
  return {context, page, key, counts, check, errors, scrolls};
}

// Exercise the pointer click counter as well as the selection actions.
async function statementClicks(page) {
  await page.setViewportSize({width: 820, height: 400});
  await scratch(page, "a; b; c; d", "d");
  const r = await code(page).getByText(";", {exact: true}).nth(1).boundingBox();
  for (let click = 1; click <= 4; ++click) {
    await page.mouse.click(r.x + r.width / 3, r.y + r.height / 2);
    await frames(page);
    if (click >= 3) {
      await page.keyboard.press(shortcut("c"));
      await frames(page);
      assert.equal(await page.evaluate(() => navigator.clipboard.readText()),
        click === 3 ? "b;" : "b; c; d", "selection after click " + click);
    }
  }
}

// A bounding box includes clipped pixels. Temporarily make the chip a hit
// target to check that the top bar really paints underneath it.
async function checkChip(page, selector) {
  const chip = page.locator(selector + " .quiver-chip-body");
  assert.match(await chip.innerText(), /\)/, "the chip offers the missing bracket");
  const hit = await chip.evaluate(el => {
    const pane = document.querySelector("#main").getBoundingClientRect();
    const r = el.getBoundingClientRect();
    const x = r.left + r.width / 2, y = r.top + 2;
    const through = [y, pane.top - 1].every(py =>
      document.elementFromPoint(x, py)?.closest("#top-bar") != null);
    const segment = el.querySelector(".chip-seg");
    const inside = segment.contains(document.elementFromPoint(x, r.bottom - 4));
    const previous = el.style.pointerEvents;
    el.style.pointerEvents = "auto";
    const above = el.contains(document.elementFromPoint(x, y));
    el.style.pointerEvents = previous;
    return {straddles: y < pane.top && r.bottom > pane.top, above, through, inside};
  });
  assert.deepEqual(hit, {straddles: true, above: true, through: true, inside: true});
  const scroll = async dy => {
    await page.locator("#main").evaluate((el, n) => { el.scrollTop += n; }, dy);
    await settle(page);
  };
  // Move the row under the toolbar but still inside the window.
  await scroll(28);
  // A chip back in the code can have a box entirely clipped by the pane.
  assert(await chip.evaluate(el => new Promise(resolve => {
    const observer = new IntersectionObserver(([entry]) => {
      observer.disconnect();
      resolve(!entry.isIntersecting);
    });
    observer.observe(el);
  })), "the chip leaves with its row");
  await scroll(-56);
  assert(await chip.evaluate(el => {
    const r = el.getBoundingClientRect();
    return getComputedStyle(el).position === "absolute" &&
      el.contains(document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2));
  }), "the chip takes modifier-clicks again inside the pane");
  await scroll(28);
}

async function firstRow(page) {
  const lines = Array.from({length: 36}, (_, i) => "let a" + i + " = " + i + " in");
  await scratch(page, lines.join("\n") + "\na18", "a0");
  await focus(page, "a18", 1);
  await page.keyboard.press("F12");
  await settle(page);
  const pane = await page.locator("#main").boundingBox();
  const definition = code(page).getByText("a18", {exact: true}).first();
  near((await definition.boundingBox()).y, pane.y + pane.height / 10, "definition jump");
  await focus(page, "18");
  await definition.evaluate(token => {
    const main = document.querySelector("#main");
    main.scrollTop += token.getBoundingClientRect().top - main.getBoundingClientRect().top;
  });
  await settle(page);
  const start = await position(page);
  assert(start.top > 0 && start.visible);
  near(start.y, pane.y, "first visible row");
  for (const key of ["7", "ArrowLeft", "ArrowRight", "Backspace", "ArrowDown", "ArrowUp"]) {
    await page.keyboard.press(key);
    await settle(page);
    const next = await position(page);
    assert.equal(next.top, start.top, key + " on a visible row");
    if (key === "7") assert(await code(page).getByText("187", {exact: true}).count());
    if (key === "ArrowDown") assert(next.y > start.y);
    if (key === "ArrowUp") near(next.y, start.y, "back on the first row");
  }
  await page.keyboard.type(" + (");
  await settle(page);
  assert.equal((await position(page)).top, start.top, "incomplete expression");
  await checkChip(page, ".chip-at-caret");
  await page.keyboard.press("ArrowLeft");
  await settle(page);
  assert.equal((await position(page)).top, start.top, "leaving the bracket");
  await checkChip(page, ".quiver-chip:not(.chip-at-caret)");
}

async function editing({page, key, scrolls, check}) {
  await page.setViewportSize({width: 820, height: 400});
  await scratch(page, "let x = 1 in\nlet y = x + 2 in\nx + y", "y");
  await probe(page, "x", 0);
  await focus(page, "x", 2);
  await page.keyboard.press("ArrowLeft");
  await settle(page);
  let last = await position(page);
  for (let i = 0; i < 13; ++i) {
    const next = await key("enter", "Enter");
    assert(next.visible, "caret after Enter " + i);
    if (last.top > 0) near(next.y, last.y, "typing at the bottom");
    last = next;
  }
  assert(last.top > 0, "typing must reach the bottom edge");
  if (check) {
    const pane = await page.locator("#main").boundingBox();
    const caret = await page.locator("#caret").boundingBox();
    near(caret.y + caret.height, pane.y + pane.height, "typing scrolls just enough");
  }
  await page.setViewportSize({width: 820, height: 250});
  await settle(page);
  const smaller = await position(page);
  near(smaller.top, last.top, "resizing without a key");
  const up = await key("move", "ArrowUp");
  assert(up.visible && up.top > last.top, "follow in the smaller pane");
  for (const action of ["2", "Backspace", "ArrowLeft", "Delete"]) {
    const evaluates = action === "2" || action === "Backspace";
    assert((await key("edit", action, evaluates)).visible, action);
  }
  scrolls.typing = [last.top, smaller.top, up.top];
}

async function fontAndScroll({page, scrolls}) {
  await page.setViewportSize({width: 890, height: 300});
  await scratch(page, Array.from({length: 24}, (_, i) => i + 1).join("+\n"), "24");
  await focus(page, "22");
  const font = async pt => {
    await page.evaluate(n => document.documentElement.style.setProperty("--base-font-size", n + "pt"), pt);
    await settle(page);
    return position(page);
  };
  const first = await position(page);
  const big = await font(18);
  assert(first.visible && big.visible && big.top > first.top, "follow the visible caret on a font change");
  const small = await font(11);
  assert(small.visible && small.top < big.top, "shrink the font");
  await page.evaluate(() => { document.querySelector("#main").scrollTop = 99; });
  await settle(page);
  const manual = await position(page);
  near(manual.top, 99, "manual scroll");
  const away = await font(16);
  assert(!manual.visible && !away.visible, "the hidden caret stays out of view");
  scrolls.font = [first.top, big.top, small.top, manual.top, away.top];
}

const cards = `type Suit = + Spades + Hearts + Clubs in
type Rank = + Ace + King + Two in
let f = fun s ->
  s in
let _ = "a line of code that is long enough to need a scroll sideways here" in
(f("x"), f([(Spades, Ace), (Hearts, King), (Clubs, Two)]), f("y"))`;

/* Measure the resulting border independently. A later render can hide
   a stripe that extended past the newly shrunken editor for one paint. */
async function firstFit({page, scrolls}, numbered = false) {
  await page.setViewportSize({width: 620, height: 500});
  await page.evaluate(() => document.documentElement.style.removeProperty("--base-font-size"));
  if (numbered) {
    const gear = page.locator('.nut-menu [title="Settings"]').first();
    await gear.dispatchEvent("mousedown", {button: 0});
    await page.locator(".settings-filter").fill("Line numbers");
    await page.getByText("Line numbers", {exact: true}).first().evaluate(e => e.click());
    await page.locator(".code-editor:not(.with-gutter) > .line-numbers").first().waitFor();
    await gear.dispatchEvent("mousedown", {button: 0});
    await settle(page);
  }
  await scratch(page, cards, "Rank");
  const display = await probe(page, "s", 1);
  await display.focus();
  await page.keyboard.press("ArrowRight");
  await settle(page);
  const hand = await position(page);
  assert(hand.sample && hand.left > 0, "start with the wide inline sample");
  await page.evaluate(() => {
    const editor = document.querySelector(".code-editor.selected");
    const edges = [];
    const observer = new ResizeObserver(() => {
      const stripe = editor.querySelector(".below-wrapper:not(.program-value)");
      if (stripe) edges.push(stripe.getBoundingClientRect().right -
        editor.getBoundingClientRect().right);
    });
    observer.observe(editor);
    window.drawerEdges = () => { observer.disconnect(); return edges; };
  });
  await settle(page);
  await page.keyboard.press(shortcut("ArrowDown"));
  await settle(page);
  const edges = await page.evaluate(() => drawerEdges());
  assert(edges.length, "editor resized on opening the drawer");
  for (const edge of edges) near(edge, 0, "drawer fits from its first layout");
  if (numbered) assert(await page.locator(".code-editor.selected:not(.with-gutter) > .line-numbers").count());
  scrolls[numbered ? "numbered" : "firstFit"] = edges;
}

async function samples({page, key, scrolls, check}) {
  await page.setViewportSize({width: 820, height: 520});
  await scratch(page, cards, "Rank");
  const probeBox = await probe(page, "s", 1);
  await probeBox.focus();
  await settle(page);
  const first = await position(page);
  const second = await key("sample", "ArrowRight");
  const third = await key("sample", "ArrowRight");
  assert(first.sample && second.sample && third.sample, "each selected sample fits");
  assert(second.left > first.left && third.left < second.left, "follow the long line and back");
  scrolls.samples = [first.left, second.left, third.left];
  const open = await key("drawer", shortcut("ArrowDown"));
  const taller = await key("value", "ArrowLeft");
  const shorter = await key("value", "ArrowLeft");
  const close = await key("drawer", shortcut("ArrowUp"));
  assert(taller.drawer > open.drawer && shorter.drawer < taller.drawer && !close.drawer, "grow, shrink and close the drawer");
  for (const v of [open, taller, shorter, close]) {
    near(v.top, first.top, "page at the top");
    near(v.y, first.y, "line owning the drawer");
    if (check) assert(v.sample, "drawer sample in view");
  }
  scrolls.drawerLeft = [open.left, taller.left, shorter.left, close.left];
  scrolls.drawer = [open.top, taller.top, shorter.top, close.top];
}

// Grow the same drawer in the middle of a scrolled program.
async function scrolledDrawer({page, scrolls}) {
  await page.setViewportSize({width: 820, height: 520});
  const body = cards.replace("\n(f(", "\nlet _ = (f(");
  const source = "let _ = 0 in\n".repeat(20) + body + " in\n" + "1+\n".repeat(16) + "1";
  await scratch(page, source, "Rank");
  const display = await probe(page, "s", 1);
  await display.focus();
  await settle(page);
  await display.evaluate(el => el.scrollIntoView({block: "center"}));
  await settle(page);
  const first = await position(page);
  assert(first.top > 0 && first.sample, "probe in a scrolled pane");
  scrolls.scrolledDrawer = [first.top];
  const heights = [];
  for (const k of [shortcut("ArrowDown"), "ArrowRight", "ArrowRight", shortcut("ArrowUp")]) {
    await page.keyboard.press(k);
    await settle(page);
    const next = await position(page);
    near(next.top, first.top, k + " at a nonzero scroll");
    near(next.y, first.y, k + " on the probe line");
    scrolls.scrolledDrawer.push(next.top);
    heights.push(next.drawer);
  }
  assert(heights[1] > heights[0] && heights[2] < heights[1] && !heights[3],
    "scrolled drawer grows, shrinks and closes");
}

// Even a one-character program exposes the clipping at a narrow width.
async function one({page, check, scrolls}) {
  await page.setViewportSize({width: 390, height: 420});
  await page.evaluate(() => document.documentElement.style.removeProperty("--base-font-size"));
  await scratch(page, "1", "1");
  const display = await probe(page, "1", 0);
  await display.focus();
  await page.setViewportSize({width: 85, height: 420});
  await settle(page);
  await page.locator(".code-scroll").first().evaluate(box => { box.scrollLeft = box.scrollWidth; });
  await settle(page);
  const before = await position(page);
  await page.keyboard.press(shortcut("ArrowDown"));
  await settle(page);
  const open = await position(page);
  await page.keyboard.press(shortcut("ArrowUp"));
  await settle(page);
  const close = await position(page);
  assert(before.sample && before.left > 0 && open.drawer && !close.drawer, "probe on 1");
  if (check) assert(open.sample && close.sample, "1 follows its focused probe");
  scrolls.one = [before.left, open.left, close.left];
  scrolls.sampleX = [before.sampleX, open.sampleX, close.sampleX];
}

// Scroll far enough to replace the whole visible range. The first paint
// needs the new probes even though geometry is measured after that render.
async function rows({page, check, scrolls}) {
  await page.setViewportSize({width: 820, height: 400});
  const source = Array.from({length: 55}, (_, i) => "let x" + i + " = " + i + " in");
  await scratch(page, source.join("\n") + "\nx54", "x0");
  await page.keyboard.press(shortcut("p"));
  await page.locator(".offside-wrapper").first().waitFor({state: "attached"});
  await settle(page);
  scrolls.rows = [];
  for (const top of [0, 420, 810]) {
    const {paints, reads, actual} = await page.evaluate(async target => {
      const main = document.querySelector("#main");
      const paints = [];
      layout.viewport = [];
      main.scrollTop = target;
      for (let i = 0; i < 4; ++i) {
        await new Promise(requestAnimationFrame);
        paints.push(Array.from(document.querySelectorAll(".offside-wrapper"),
          el => Number(el.dataset.row)));
      }
      const reads = layout.viewport;
      layout.viewport = null;
      return {paints, reads, actual: main.scrollTop};
    }, top);
    near(actual, top, "scroll to automatic probes");
    const first = paints[0];
    assert(first.length && first.length < source.length, "some rows culled");
    assert.deepEqual(first, paints.at(-1), "first paint already has the scrolled rows");
    scrolls.rows.push([actual, first[0], first.at(-1)]);
    if (check) {
      assert(reads.length && reads.every(r => r[1]), "viewport outside the layout pass");
      const distinct = new Set(reads.map(([f, , name]) => f + "/" + name));
      assert.equal(distinct.size, reads.length, "one read per pane and code container");
    }
  }
  if (check) await taller(page);
  assert(scrolls.rows[2][1] > scrolls.rows[0][2], "scroll beyond the first range");
  await page.keyboard.press(shortcut("p"));
  await settle(page);
}

// A height change must expose the new rows even without an editor action.
async function taller(page) {
  const last = () => page.locator(".offside-wrapper").evaluateAll(nodes =>
    Math.max(...nodes.map(n => Number(n.dataset.row))));
  const scroll = async top => {
    await page.locator("#main").evaluate((el, y) => { el.scrollTop = y; }, top);
    await settle(page);
  };
  // A scroll in the resize handler needs the new height on the first paint.
  await scroll(420);
  const oldLast = await last();
  await page.evaluate(() => {
    const main = document.querySelector("#main");
    layout.firstRows = new Promise(resolve => {
      window.addEventListener("resize", () => {
        main.scrollTop += 10;
        requestAnimationFrame(() => resolve(Array.from(
          document.querySelectorAll(".offside-wrapper"), n => Number(n.dataset.row))));
      }, {once: true});
    });
  });
  await page.setViewportSize({width: 820, height: 900});
  const first = await page.evaluate(() => layout.firstRows);
  await settle(page);
  near(await page.locator("#main").evaluate(el => el.scrollTop), 430, "scroll while growing");
  assert(first.at(-1) >= oldLast + 15, "new rows on the first paint");
  assert.deepEqual(first, await page.locator(".offside-wrapper").evaluateAll(
    nodes => nodes.map(n => Number(n.dataset.row))), "first larger frame has all the probes");

  await page.setViewportSize({width: 820, height: 400});
  await scroll(0);
  const before = await last();
  await page.setViewportSize({width: 820, height: 900});
  await settle(page);
  const after = await last();
  assert(after >= before + 15, "a taller pane shows the new probes without a key");
  await scroll(10);
  assert.equal(await last(), after, "a short scroll still uses the taller pane");
}

// Resize the focused stack in both directions without changing the sample.
async function breadcrumbs(page) {
  await page.setViewportSize({width: 900, height: 600});
  await scratch(page, "let function0 = fun x -> x in\n" +
    "let function1 = fun y -> function0(y) in\n" +
    "let function2 = fun y -> function1(y) in\n" +
    "let function3 = fun y -> function2(y) in\n" +
    "(function3(1), function3(2))", "function0");
  const display = await probe(page, "x", 1);
  await display.focus();
  await page.keyboard.press("ArrowRight");
  const path = async (width, expected = "function0") => {
    await page.setViewportSize({width, height: 600});
    await settle(page);
    const result = await page.locator("#sample-focus-bar .breadcrumbs").evaluate(bar => {
      const focus = bar.querySelector(".breadcrumb-entry.focused");
      const name = focus.querySelector(".breadcrumb-name") ?? focus;
      // A pill's padding and title can survive even when no letter does.
      const first = document.createRange();
      first.selectNodeContents(name);
      first.setEnd(name.firstChild, 1);
      const letter = first.getBoundingClientRect();
      const box = name.getBoundingClientRect();
      const reachable = el => {
        const r = el.getBoundingClientRect();
        const hit = x => el.contains(document.elementFromPoint(x, r.top + r.height / 2));
        return r.width > 0 && hit(r.left + 1) && hit(r.right - 1);
      };
      const hitsName = x => name.contains(document.elementFromPoint(x, letter.top + letter.height / 2));
      return {
        clear: reachable(bar.parentElement.querySelector(".clear-all")),
        jump: reachable(bar.querySelector(".breadcrumb-body")),
        letter: letter.width > 0 && letter.right <= box.right + 0.5 &&
          hitsName(letter.left + 1) && hitsName(letter.right - 1),
        fits: bar.scrollWidth <= bar.clientWidth,
        names: Array.from(bar.querySelectorAll(".breadcrumb-entry"), n => n.innerText),
        focused: focus.innerText,
        inView: name.clientWidth > 0 && focus.getBoundingClientRect().right <= bar.getBoundingClientRect().right,
        readable: name.scrollWidth <= name.clientWidth,
        tooltip: focus.title
      };
    });
    assert(result.clear, "Clear all must be reachable at " + width);
    assert(result.jump, "jump to body must be reachable at " + width);
    assert.equal(result.focused, expected, "the chosen call stays on the path");
    assert(result.letter, "the first letter of " + expected + " must be visible at " + width);
    return result;
  };
  const wide = await path(900);
  assert(wide.fits && wide.names.length >= 4, "all calls visible");
  const small = await path(540);
  assert(small.fits && small.names.length < wide.names.length, "collapse calls when the bar narrows");
  assert.deepEqual(await path(900), wide, "recover the call path without a key");
  const narrow = await path(400);
  assert.equal(narrow.focused, "function0", "keep the selected call");
  assert(narrow.fits && narrow.inView && narrow.readable, "the entire focused name fits without outer calls");
  const tiny = await path(300);
  assert(tiny.fits && tiny.inView && tiny.tooltip.includes("function0"), "one long call stays accessible");
  assert.deepEqual(await path(900), wide, "recover from a single call");
  // A menu needs its sample's final position. Its non-clipping display
  // must not be measured a second time in the same frame.
  await display.locator(".sample").first().click({button: "right"});
  await page.locator(".floating-fixed").first().waitFor();
  await settle(page);
  await page.keyboard.press("Escape");
  await settle(page);
  await visibleAtEveryFocus(page, path);
}

// Each selected call must show at least its first letter as the pane shrinks.
async function visibleAtEveryFocus(page, path) {
  const bar = page.locator("#sample-focus-bar");
  for (let i = 0; i < 4; ++i) {
    if (i) {
      await bar.focus();
      await page.keyboard.press("ArrowLeft");
    }
    for (const width of [85, 165, 260, 400, 540, 900]) {
      const at = await path(width, "function" + i);
      if (width >= 400) assert(at.readable, "read the selected name");
    }
  }

  // Only one call. The same space can be left by a narrow window or a sidebar.
  await scratch(page, "let f = fun x -> x in\n(f(1), f(2))", "f");
  const short = await probe(page, "x", 1);
  await short.focus();
  await page.keyboard.press("ArrowRight");
  const gear = page.locator('.nut-menu [title="Settings"]').first();
  await gear.dispatchEvent("mousedown", {button: 0});
  await page.locator(".settings-filter").waitFor();
  assert((await path(660, "f")).readable, "f beside Settings");
  await gear.dispatchEvent("mousedown", {button: 0});
  await page.locator(".settings-filter").waitFor({state: "hidden"});
  for (const width of [260, 165, 85, 900]) {
    assert((await path(width, "f")).readable, "one letter fits");
  }

  // The pin hangs outside the last entry. Without the separator it can
  // intercept a click on the left edge of the jump-to-body button.
  await short.focus();
  await page.keyboard.press("p");
  const pin = bar.locator(".pin-icon");
  await pin.waitFor();
  for (const width of [85, 100, 120, 165, 180, 240, 900]) {
    await page.setViewportSize({width, height: 600});
    await settle(page);
    const targets = await pin.evaluate(icon => {
      const body = icon.closest(".breadcrumbs").querySelector(".breadcrumb-body");
      const p = icon.getBoundingClientRect(), b = body.getBoundingClientRect();
      return p.right <= b.left &&
        document.elementFromPoint(p.left + p.width / 2, p.top + p.height / 2) === icon &&
        document.elementFromPoint(b.left + 1, b.top + b.height / 2) === body;
    });
    assert(targets, "separate pin and jump targets at " + width);
  }
}

async function cells({page, scrolls}) {
  await page.evaluate(() => document.documentElement.style.setProperty("--base-font-size", "12pt"));
  await page.setViewportSize({width: 1120, height: 920});
  await page.locator(".mode-name select").selectOption("Exercises");
  await settle(page);
  const editors = page.locator(".code-editor");
  const top = () => page.locator("#main").evaluate(el => el.scrollTop);
  await page.evaluate(() => { document.querySelector("#main").scrollTop = 100; });
  await settle(page);
  const initial = await top();
  near(initial, 100, "scrolled exercises");
  scrolls.cells = [initial];
  for (const i of [0, 1, 0]) {
    const b = await editors.nth(i).boundingBox();
    await page.mouse.click(b.x + 50 + i * 70, b.y + 18);
    await settle(page);
    assert(await editors.nth(i).evaluate(e => e.classList.contains("selected")), "select cell " + i);
    scrolls.cells.push(await top());
    near(scrolls.cells.at(-1), initial, "switching cells");
  }
}

async function slides({page, check, scrolls}) {
  await page.setViewportSize({width: 980, height: 245});
  await page.locator(".mode-name select").selectOption("Tutorial");
  await settle(page);
  const select = page.locator("#slide-navigation select").last();
  const scroll = async top => {
    await page.locator("#main").evaluate((m, y) => { m.scrollTop = y; }, top);
    await settle(page);
  };
  const change = async (...indices) => {
    await select.evaluate((s, values) => {
      for (const i of values) {
        s.selectedIndex = i;
        s.dispatchEvent(new Event("change", {bubbles: true}));
      }
    }, indices);
    await settle(page);
    assert.equal(await select.evaluate(s => s.selectedIndex), indices.at(-1));
    return page.locator("#main").evaluate(m => m.scrollTop);
  };
  await change(0);
  await scroll(130);
  await change(1);
  await scroll(60);
  assert.equal(await change(0), 130);
  const kept = await change(1, 0);
  assert.equal(kept, 130);
  const restored = await change(1);
  scrolls.slides = [kept, restored];
  if (check) near(restored, 60, "a slide skipped before paint keeps its own scroll");
}

async function undoDrawer({page, check}) {
  await page.setViewportSize({width: 620, height: 500});
  await page.evaluate(() => document.documentElement.style.removeProperty("--base-font-size"));
  await scratch(page, cards, "Rank");
  const display = await probe(page, "s", 1);
  await display.focus();
  await page.keyboard.press("ArrowRight");
  await settle(page);
  await page.keyboard.press(shortcut("ArrowDown"));
  await settle(page);
  // The hand is open. Closing it and undoing retains keyboard focus.
  const undo = shortcut("z");
  for (const key of ["ArrowRight", "ArrowLeft", shortcut("ArrowUp"), undo, shortcut("Shift+z")]) {
    await page.keyboard.press(key);
    await settle(page);
    if (key.endsWith("+z")) {
      const state = await position(page);
      assert.equal(!!state.drawer, key === undo, key + " changes the drawer");
      assert(await page.locator(".live-offside:focus").count(), key + " keeps focus");
      if (check) assert(state.sample, key + " keeps the focused sample visible");
    }
  }
}

// The editor opens the fixed menu at the bottom corner of the clicked caret.
async function menuAtPointer(page) {
  await page.setViewportSize({width: 1050, height: 720});
  await scratch(page, "42", "42");
  // Older browsers also apply layout containment to size query containers.
  await page.locator("#main").evaluate(pane => {
    if (getComputedStyle(pane).containerType.includes("size")) pane.style.contain = "layout";
  });
  const caret = await page.locator(".code-editor.selected #caret").boundingBox();
  const x = Math.round(caret.x);
  const y = Math.floor(caret.y + caret.height);
  await page.mouse.click(x, y, {button: "right"});
  const menu = page.locator("#main #editor-context-menu");
  await menu.waitFor();
  await settle(page);
  const box = await menu.boundingBox();
  near(box.x, x, "menu at pointer horizontally");
  near(box.y, y, "menu at pointer vertically");
  await page.keyboard.press("Escape");
  await settle(page);
}

// Results stay flush with the code and supply any space they already occupy.
async function resultSpace(page, main) {
  const result = main.locator(".cell-result").first();
  const tall = await main.evaluate(m => Math.ceil(m.clientHeight * 1.25));
  await result.evaluate((el, h) => { el.style.minHeight = h + "px"; }, tall);
  await settle(page);
  const bounds = await main.evaluate(m => {
    const code = m.querySelector(".code-scroll").getBoundingClientRect();
    const result = m.querySelector(".cell-result").getBoundingClientRect();
    return {gap: result.top - code.bottom, height: m.scrollHeight,
      content: code.height + result.height};
  });
  near(bounds.gap, 0, "result follows the code");
  near(bounds.height, bounds.content, "tall result supplies the scroll range");
  await result.click({position: {x: 8, y: 8}});
  await result.evaluate(el => el.style.removeProperty("min-height"));
}

// Every program scrolls until its last line reaches the top of the pane.
// A one-line program already starts near the top, so its range is at most
// the cell's own top padding.
async function pageEnd(page) {
  // firstFit can leave the sample bar open. Start with the normal Scratch height.
  const bar = page.locator("#sample-focus-bar");
  const main = page.locator("#main");
  const programs = [
    [1, "1", "1"],
    [2, "let x = 1 in\n42", "42"],
    [6, "1+\n".repeat(5) + "42", "42"],
    [29, "let x = 1 in\n".repeat(28) + "43", "43"],
  ];
  for (const [lines, source, token] of programs) {
    await page.setViewportSize({width: 820, height: 600});
    await bar.evaluate(el => { el.style.height = "0px"; });
    await settle(page);
    await scratch(page, source, token);
    const heights = lines === 29
      ? [[600, "0px"], [400, "100px"], [600, "0px"]]
      : [[600, "0px"], [400, "100px"]];
    for (const [height, barHeight] of heights) {
      await page.setViewportSize({width: 820, height});
      await bar.evaluate((el, h) => { el.style.height = h; }, barHeight);
      await settle(page);
      await main.evaluate(m => { m.scrollTop = m.scrollHeight; });
      await settle(page);
      const {top, caretTop, prevBottom, range, padding, target} = await main.evaluate(m => {
        const box = m.getBoundingClientRect();
        const ed = m.querySelector(".code-editor.selected");
        const row = ed.querySelector("#caret").getBoundingClientRect();
        const above = Array.from(ed.querySelectorAll(".code .token"),
          t => t.getBoundingClientRect()).filter(r => r.top < row.top - 1);
        return {
          top: box.top,
          caretTop: row.top,
          prevBottom: above.length ? Math.max(...above.map(r => r.bottom)) : null,
          range: m.scrollHeight - m.clientHeight,
          padding: parseFloat(getComputedStyle(ed).paddingTop),
          target: document.elementFromPoint(box.left + 8, box.bottom - 8).id
        };
      });
      const label = lines + " lines at height " + height;
      assert(Math.abs(caretTop - top) <= 2,
        label + ": last caret top " + caretTop + " vs pane top " + top);
      assert((await position(page)).visible, label + ": caret visible");
      if (lines === 1) {
        assert.equal(prevBottom, null, label + ": no line above");
        assert(range > 0 && range <= Math.ceil(padding),
          label + ": one-line range " + range + " exceeds cell padding " + padding);
      } else {
        assert(prevBottom !== null && prevBottom <= top,
          label + ": line above bottom " + prevBottom + " still below pane top " + top);
      }
      assert.equal(target, "main", label + ": empty space lets pointer events through");
    }
  }
  await bar.evaluate(el => el.style.removeProperty("height"));
  await settle(page);
  await resultSpace(page, main);
}

/* Left and Right on one line never alternate which edge is clipped.
   If the row fits without padding, it must be fully visible. */
async function tinyPane({page, scrolls}) {
  await page.setViewportSize({width: 840, height: 340});
  await page.evaluate(() => document.documentElement.style.removeProperty("--base-font-size"));
  await scratch(page, Array.from({length: 31}, (_, i) => i + 1).join("+\n"), "31");
  await focus(page, "22");
  const {bar, row} = await page.evaluate(() => ({
    bar: innerHeight - document.querySelector("#main").clientHeight,
    row: document.querySelector("#caret").getBoundingClientRect().height
  }));
  scrolls.tiny = [];
  for (const height of [Math.floor(row) - 3, Math.ceil(row)]) {
    await page.setViewportSize({width: 840, height: bar + height});
    await settle(page);
    const top = () => page.locator("#caret").evaluate(el => el.style.top);
    const sameRow = await top();
    const positions = [];
    for (const key of ["ArrowLeft", "ArrowRight", "ArrowLeft", "ArrowRight"]) {
      await page.keyboard.press(key);
      await settle(page);
      const p = await position(page);
      assert.equal(await top(), sameRow, "move along the same row");
      if (height >= row) assert(p.visible, "the whole caret fits without margins");
      positions.push(p.top);
    }
    assert(positions[0] > 0, "reach a scrolled line");
    assert.equal(new Set(positions).size, 1, "same line, same scroll");
    scrolls.tiny.push(positions);
  }
}

// Reproduce a result cell's isolation with a panel overlapping the menu.
async function editorMenu(page) {
  await page.setViewportSize({width: 900, height: 600});
  await scratch(page, "1", "1");
  const editor = page.locator(".code-editor.selected").first();
  await editor.evaluate(e => e.style.isolation = "isolate");
  const menu = page.locator("#editor-context-menu");
  const caret = editor.locator("#caret");
  const open = async () => {
    await code(page).getByText("1", {exact: true}).first().click({
      button: "right", position: {x: 1, y: 5}
    });
    await menu.waitFor();
    await settle(page);
  };
  await open();
  await menu.locator(".named-menu-item").first().dispatchEvent("wheel");
  await settle(page);
  assert(await menu.isVisible(), "scrolling a menu row keeps the menu open");
  const start = await caret.boundingBox();
  const box = await menu.boundingBox();
  near(box.x, start.x, "menu left edge");
  near(box.y, start.y + start.height, "menu top edge");
  assert.equal(await menu.evaluate(m => getComputedStyle(m.parentElement).backgroundColor),
    "rgba(0, 0, 0, 0)", "the backdrop is transparent");
  assert(await menu.evaluate(m => {
    const panel = document.createElement("div");
    panel.id = "cover";
    panel.style.cssText = "position:fixed;inset:0;z-index:999";
    document.body.append(panel);
    const r = m.getBoundingClientRect();
    return m.contains(document.elementFromPoint(r.left + 12, r.top + 12));
  }), "the editor menu receives clicks above a neighbouring panel");
  const dismiss = async () => {
    await page.mouse.click(start.x + 45, start.y + start.height / 2);
    await menu.waitFor({state: "detached"});
    await settle(page);
  };
  await dismiss();
  near((await caret.boundingBox()).x, start.x, "caret under the panel");
  await page.locator("#cover").evaluate(e => e.remove());
  await open();
  await dismiss();
  assert((await caret.boundingBox()).x > start.x + 2, "uncovered editor moves the caret");
  await open();
  await page.mouse.move(start.x + 45, start.y + start.height / 2);
  await page.mouse.wheel(0, 90);
  await menu.waitFor({state: "detached"});
  await settle(page);
  await open();
  await page.keyboard.press("Escape");
  await menu.waitFor({state: "detached"});
  await editor.evaluate(e => e.style.removeProperty("isolation"));
}

const PARTS = [
  {name: "emptyCopy", checkOnly: true, run: h => emptyCopy(h.page)},
  {name: "statementClicks", checkOnly: true, run: h => statementClicks(h.page)},
  {name: "firstRow", checkOnly: true, run: h => firstRow(h.page)},
  {name: "editing", run: editing},
  {name: "fontAndScroll", run: fontAndScroll},
  {name: "samples", run: samples},
  {name: "scrolledDrawer", run: scrolledDrawer},
  {name: "one", run: one},
  {name: "rows", run: rows},
  {name: "cells", run: cells},
  {name: "firstFit", run: h => firstFit(h)},
  {name: "undoDrawer", run: undoDrawer},
  {name: "slides", run: slides},
  {name: "breadcrumbs", checkOnly: true, run: h => breadcrumbs(h.page)},
  {name: "editorMenu", checkOnly: true, run: h => editorMenu(h.page)},
  {name: "firstFitNumbered", checkOnly: true, run: h => firstFit(h, true)},
  {name: "pageEnd", checkOnly: true, run: h => pageEnd(h.page)},
  {name: "menuAtPointer", checkOnly: true, run: h => menuAtPointer(h.page)},
  {name: "tinyPane", checkOnly: true, run: tinyPane},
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

async function run(url, check, names = []) {
  const selected = selectParts(names);
  const browser = await launchBrowser();
  try {
    const counts = {};
    const scrolls = {};
    const errors = [];
    const stats = {passes: 0, frames: 0, displays: 0, bar: 0, outside: 0, duplicate: 0};
    const failures = [];
    const prefix = check ? "" : "dev/";
    for (const part of selected) {
      if (!check && part.checkOnly) continue;
      const h = await harness(browser, url, check, counts, scrolls);
      let partError = null;
      try {
        await part.run(h);
      } catch (e) {
        partError = e;
      }
      if (h.errors.length) {
        errors.push(...h.errors.map(err => part.name + ": " + err));
      }
      try {
        const partStats = await h.page.evaluate(() => {
          const {calls, owner, displays, bar, outside, duplicate} = layout;
          const passes = calls.filter(a => a[1] === owner).map(a => a[0]);
          return {passes: passes.length, frames: new Set(passes).size,
            displays, bar, outside, duplicate};
        });
        for (const k of Object.keys(stats)) stats[k] += partStats[k];
        if (!partError) {
          assert.deepEqual(h.errors, [], "page errors");
          if (check) {
            assert.equal(partStats.frames, partStats.passes, "one page pass per frame");
            assert.equal(partStats.outside, 0, "measure displays and bar only after layout");
            assert.equal(partStats.duplicate, 0, "one read per display and bar per frame");
          }
        }
      } catch (e) {
        if (!partError) partError = e;
      } finally {
        await h.context.close();
      }
      if (partError) {
        const message = partError.message || String(partError);
        failures.push({name: prefix + part.name, message});
        console.error("FAIL", prefix + part.name + ":", message);
      } else {
        console.log("PASS", prefix + part.name);
      }
    }
    console.log(check ? "branch" : "dev", browser.version(),
      JSON.stringify({counts, scroll: scrolls, stats, errors}));
    const checkFinal = (label, fn) => {
      try {
        fn();
      } catch (e) {
        const message = e.message || String(e);
        failures.push({name: prefix + label, message});
        console.error("FAIL", prefix + label + ":", message);
      }
    };
    if (!failures.length) {
      checkFinal("page errors", () => assert.deepEqual(errors, [], "page errors"));
    }
    if (check && !names.length) {
      checkFinal("layout stats", () => {
        assert(stats.passes && stats.displays, "exercise the page observer and display reads");
        assert.equal(stats.frames, stats.passes, "one page pass per frame");
        assert(stats.bar > 0, "exercise the bar measurement");
        assert.equal(stats.outside, 0, "measure displays and bar only after layout");
        assert.equal(stats.duplicate, 0, "one read per display and bar per frame");
      });
    }
    return {counts, scroll: scrolls, failures};
  } finally {
    await browser.close();
  }
}

async function main() {
  const args = process.argv.slice(2);
  if (args.includes("--list")) {
    console.log(PARTS.map(p => p.name).join("\n"));
    return;
  }
  const [url, ...rest] = args;
  assert(url, "node test/layout_browser.js URL [DEV_URL] [PART...]");
  const isUrl = s => /^[a-zA-Z][a-zA-Z0-9+.-]*:\/\//.test(s);
  const dev = rest[0] && isUrl(rest[0]) ? rest[0] : undefined;
  const names = dev ? rest.slice(1) : rest;
  const [branch, base] = await Promise.all([
    run(url, true, names),
    dev && run(dev, false, names),
  ]);
  const failures = [...branch.failures, ...(base ? base.failures : [])];
  if (dev && !failures.length) {
    for (const [name, keys] of Object.entries(branch.counts)) {
      try {
        assert(base.counts[name], "dev missing counts for " + name);
        assert.equal(keys.length, base.counts[name].length, name);
        keys.forEach((n, i) => assert(n <= base.counts[name][i],
          name + " key " + i + " used " + n + " layouts against " + base.counts[name][i]));
      } catch (e) {
        failures.push({name: "compare/" + name, message: e.message || String(e)});
      }
    }
    for (const group of ["samples", "rows", "cells"]) {
      if (names.length && !(group in branch.scroll) && !(group in base.scroll)) continue;
      try {
        assert.deepEqual(branch.scroll[group], base.scroll[group], group + " scrolled place");
      } catch (e) {
        failures.push({name: "compare/" + group, message: e.message || String(e)});
      }
    }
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
