// Run with playwright-core and a Chromium executable. Serve the two release
// builds separately, then run node test/layout_browser.js URL [LAYOUT_URL].
// Run just the sidebar hit test with node test/layout_browser.js URL --diagram.
// Each browser counts its own layouts. Read positions only after the count.
"use strict";
const assert = require("node:assert/strict");
const { chromium } = require("playwright-core");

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
  window.stepsMeasured = [];
  window.ResizeObserver = class extends ResizeObserver {
    constructor(callback) {
      const id = ++observer;
      super((entries, self) => {
        if (entries.some(e => e.target === document.documentElement)) layout.owner = id;
        layout.calls.push([frame, id]);
        for (const e of entries) if (e.target.matches(".steps-drawer, .steps-drawer > .drawer-height")) {
          stepsMeasured.push(e.borderBoxSize[0].blockSize);
        }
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

async function scratch(page, source, token, visible = source) {
  await page.locator(".mode-name select").selectOption("Scratch");
  // Check focusability before the next frame restores focus to an editor.
  assert(await page.locator("#page").evaluate(el => {
    el.focus();
    return document.activeElement === el;
  }),
    "the page shortcut handler must be focusable");
  await frames(page);
  await page.locator(".code-editor").first().click({position: {x: 50, y: 10}});
  // Switching modes may leave the editor unselected for a frame.
  // Let the click take effect before Select All.
  await page.locator(".code-editor.selected").first().waitFor();
  await frames(page);
  await page.keyboard.press("Control+a");
  await frames(page);
  await page.evaluate(text => navigator.clipboard.writeText(text), source);
  await page.keyboard.press("Control+v");
  await code(page).getByText(token, {exact: true}).first().waitFor();
  await settle(page);
  const pasted = await code(page).innerText();
  const tokens = text => text.replaceAll(/\s|\u200b/g, "");
  assert.equal(tokens(pasted), tokens(visible), "Scratch contains only the requested program");
}

const focus = (page, name, nth = 0) =>
  focusToken(page, code(page).getByText(name, {exact: true}).nth(nth));

// A bare caret cannot supply a clipboard entry or a deletion for Cut.
async function emptyCopy(page) {
  await page.setViewportSize({width: 820, height: 400});
  await scratch(page, "7", "7");
  await page.keyboard.press("ArrowLeft");
  await frames(page);
  await page.evaluate(() => {
    window.attempts = 0;
    navigator.clipboard.writeText = () => {
      ++window.attempts;
      return Promise.reject(Error("denied"));
    };
  });
  for (const key of ["Control+c", "Control+x"]) {
    await page.keyboard.press(key);
    await frames(page);
    assert.equal(await page.evaluate(() => window.attempts), 0, key + " with no selection");
    assert.equal(await page.locator("#copy-toast").textContent(), "");
    assert.equal(await page.evaluate(() => navigator.clipboard.readText()), "7");
    assert.equal(await code(page).getByText("7", {exact: true}).count(), 1);
  }
  await page.evaluate(() => { delete navigator.clipboard.writeText; });
}

// Exercise the browser's real fallback with a different string from the paste.
async function fallbackCopy(page) {
  await scratch(page, "12345", "12345");
  await page.keyboard.press("Shift+ArrowLeft");
  await frames(page);
  await page.evaluate(() => {
    navigator.clipboard.writeText = () => Promise.reject(Error("denied"));
  });
  await page.keyboard.press("Control+c");
  await frames(page);
  await page.evaluate(() => { delete navigator.clipboard.writeText; });
  assert.equal(await page.evaluate(() => navigator.clipboard.readText()), "5");
  assert.equal(await page.locator(".code-editor.selected:focus").count(), 1);
  const status = page.locator("#copy-toast");
  assert.equal(await status.textContent(), "Copied!");
  assert(await status.isVisible(), "fallback notice is visible");
  await page.waitForFunction(() => !document.querySelector("#copy-toast").textContent);
}

// A delayed rejection must not retry an older copy over a newer one.
async function pendingCopy(page) {
  await scratch(page, "1+2", "2");
  await page.keyboard.press("Control+a");
  await frames(page);
  await page.evaluate(() => {
    navigator.clipboard.writeText = text => new Promise((_, reject) => {
      window.rejectCopy = () => { reject(Error("denied")); return text; };
    });
  });
  await page.keyboard.press("Control+c");
  await page.evaluate(() => { delete navigator.clipboard.writeText; });
}

async function lateCopy(page) {
  await pendingCopy(page);
  await page.keyboard.press("ArrowRight");
  await page.keyboard.press("Shift+ArrowLeft");
  await frames(page);
  await page.keyboard.press("Control+c");
  await page.waitForFunction(() => document.querySelector("#copy-toast").textContent);
  const clipboard = () => page.evaluate(() => navigator.clipboard.readText());
  assert.equal(await clipboard(), "2");
  assert.equal(await page.evaluate(() => window.rejectCopy()), "1+2");
  await frames(page);
  assert.equal(await clipboard(), "2", "late rejection preserves the newer copy");
  await page.waitForFunction(() => !document.querySelector("#copy-toast").textContent);
}

const toggleSettings = page =>
  page.locator('.nut-menu [title="Settings"]').first().dispatchEvent("mousedown", {button: 0});

// The filter uses native clipboard events and stops their propagation.
async function nativeCopy(page) {
  for (const key of ["Control+c", "Control+x"]) {
    await pendingCopy(page);
    await toggleSettings(page);
    const filter = page.locator(".settings-filter");
    await filter.fill("font");
    await filter.selectText();
    await page.keyboard.press(key);
    const clipboard = () => page.evaluate(() => navigator.clipboard.readText());
    assert.equal(await clipboard(), "font");
    assert.equal(await page.evaluate(() => window.rejectCopy()), "1+2");
    await frames(page);
    assert.equal(await clipboard(), "font", key + " supersedes the editor copy");
    assert.equal(await page.locator("#copy-toast").textContent(), "");
    await toggleSettings(page);
    await frames(page);
  }
}

// A second successful write gets the full two seconds. Neither a pending
// write nor failure of both clipboard paths should announce success.
async function copyNotice(page) {
  await scratch(page, "12345", "12345");
  await page.keyboard.press("Control+a");
  await frames(page);
  const status = page.locator('#page-layout > #copy-toast[role="status"]');
  assert.equal(await status.count(), 1, "one page-wide copy notice");
  await page.evaluate(() => {
    navigator.clipboard.writeText = text => new Promise((ok, fail) => {
      window.copiedText = text;
      window.finishCopy = success => success ? ok() : fail(Error("denied"));
    });
    document.execCommand = () => false;
  });
  await page.clock.install();
  await page.clock.pauseAt(new Date(Date.now() + 1000));
  const copy = async success => {
    await page.keyboard.press("Control+c");
    assert.equal(await page.evaluate(() => window.copiedText), "12345");
    if (!success) assert.equal(await status.textContent(), "");
    await page.evaluate(ok => {
      window.finishCopy(ok);
      delete window.finishCopy;
    }, success);
  };
  await page.keyboard.press("Control+c");
  await page.evaluate(() => { window.olderCopy = window.finishCopy; });
  await copy(false);
  assert.equal(await status.textContent(), "");
  await page.evaluate(() => window.olderCopy(true));
  assert.equal(await status.textContent(), "", "superseded completion stays silent");
  await copy(true);
  assert.equal(await status.textContent(), "Copied!");
  await page.clock.fastForward(1500);
  await copy(true);
  await page.clock.fastForward(600);
  assert.equal(await status.textContent(), "Copied!");
  await page.clock.fastForward(1500);
  assert.equal(await status.textContent(), "");
}

async function focusToken(page, term) {
  await term.scrollIntoViewIfNeeded();
  const r = await term.boundingBox();
  await page.mouse.click(r.x + r.width - 1, r.y + r.height / 2);
  await settle(page);
}

async function probe(page, name, nth) {
  await focus(page, name, nth);
  await page.keyboard.press("Control+e");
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
  const drawer = document.querySelector(".below-wrapper:not(.program-value)")?.getBoundingClientRect();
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

async function harness(browser, url, check) {
  const page = await browser.newPage({permissions: ["clipboard-read", "clipboard-write"],
    viewport: {width: 820, height: 400}});
  page.setDefaultTimeout(15000);
  const errors = [];
  page.on("pageerror", e => errors.push(e.message));
  page.on("console", msg => {
    if (msg.type() === "error" && msg.text().includes("AfterLayout")) errors.push(msg.text());
  });
  await page.addInitScript(audit);
  await page.goto(url);
  const session = await page.context().newCDPSession(page);
  await session.send("Performance.enable");
  const total = async () => (await session.send("Performance.getMetrics")).metrics
    .find(m => m.name === "LayoutCount").value;
  const counts = {};
  async function key(group, name, evaluates = false) {
    const done = evaluates && await page.evaluate(() => layout.acknowledged);
    const before = await total();
    await page.keyboard.press(name);
    if (evaluates) {
      // The first message can be the liveness ping. Wait until this cell
      // has applied the result, then include the layouts of its rendering.
      await page.waitForFunction(n => {
        const status = document.getElementById("dynamics") ??
          document.querySelector(".code-editor.selected")?.closest(".cell")?.querySelector(".cell-result");
        return layout.acknowledged > n && !!status?.querySelector(".status.ok");
      }, done);
    }
    await settle(page);
    (counts[group] ??= []).push(await total() - before);
    return position(page);
  }
  return {page, key, counts, check, errors, scrolls: {}};
}

// Exercise the pointer click counter as well as the selection actions.
async function statementClicks(page) {
  await scratch(page, "a; b; c; d", "d");
  const r = await code(page).getByText(";", {exact: true}).nth(1).boundingBox();
  for (let click = 1; click <= 4; ++click) {
    await page.mouse.click(r.x + r.width / 3, r.y + r.height / 2);
    await frames(page);
    if (click >= 3) {
      await page.keyboard.press("Control+c");
      await frames(page);
      assert.equal(await page.evaluate(() => navigator.clipboard.readText()),
        click === 3 ? "b;" : "b; c; d", "selection after click " + click);
    }
  }
}

async function editing({page, key, scrolls}) {
  await scratch(page, "let x = 1 in\nlet y = x + 2 in\nx + y", "y");
  await probe(page, "x", 0);
  await focus(page, "x", 2);
  await page.keyboard.press("ArrowLeft");
  await settle(page);
  let last = await position(page);
  for (let i = 0; i < 13; ++i) {
    const next = await key("enter", "Enter");
    assert(next.visible, "caret after Enter " + i);
    if (last.top > 0) near(next.y, last.y, "typing at the margin");
    last = next;
  }
  assert(last.top > 0, "typing must reach the bottom margin");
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
    await toggleSettings(page);
    await page.locator(".settings-filter").fill("Line numbers");
    await page.getByText("Line numbers", {exact: true}).first().evaluate(e => e.click());
    await page.locator(".code-editor:not(.with-gutter) > .line-numbers").first().waitFor();
    await toggleSettings(page);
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
  await page.keyboard.press("Control+ArrowDown");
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
  assert.equal(await page.locator(".breadcrumb-entry.focused").textContent(), "f",
    "focus the first call before moving between samples");
  const second = await key("sample", "ArrowRight");
  const third = await key("sample", "ArrowRight");
  assert(first.sample && second.sample && third.sample, "each selected sample fits");
  assert(second.left > first.left && third.left < second.left, "follow the long line and back");
  scrolls.samples = [first.left, second.left, third.left];
  const open = await key("drawer", "Control+ArrowDown");
  const taller = await key("value", "ArrowLeft");
  const shorter = await key("value", "ArrowLeft");
  const close = await key("drawer", "Control+ArrowUp");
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
  for (const k of ["Control+ArrowDown", "ArrowRight", "ArrowRight", "Control+ArrowUp"]) {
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
  await page.keyboard.press("Control+ArrowDown");
  await settle(page);
  const open = await position(page);
  await page.keyboard.press("Control+ArrowUp");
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
  await page.keyboard.press("Control+p");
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
  await page.keyboard.press("Control+p");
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

// Each sample can have its own menu in the DOM, including the program value.
const showSteps = sample => sample.getByText("Show steps", {exact: true});

// A stepper never covers the sample's menu, and the next sample gets its
// own measurement even when the drawer keeps exactly the same size.
async function switchCalls(page) {
  await scratch(page, "let f = fun x -> x in (f(1), f(2))", "f");
  const display = await probe(page, "x", 1);
  await display.focus();
  await settle(page);
  for (const [key, value] of [[null, "1"], ["ArrowRight", "2"], ["ArrowLeft", "1"]]) {
    if (key) {
      await display.focus();
      await page.keyboard.press(key);
      await settle(page);
    }
    const sample = display.locator(".sample").first();
    assert.equal((await sample.innerText()).replaceAll("\u200b", "").trim(), value);
    if (key === "ArrowLeft") await page.keyboard.press("/");
    else await sample.click({button: "right"});
    const show = showSteps(sample);
    await show.waitFor();
    await settle(page);
    assert(await show.evaluate(el => {
      const r = el.getBoundingClientRect();
      return el.contains(document.elementFromPoint(r.x + r.width / 2, r.y + r.height / 2));
    }), "Show steps must receive the click above the old stepper");
    await show.click();
    const steps = page.locator(".steps-drawer");
    await steps.waitFor();
    await settle(page);
    const lines = (await steps.innerText()).replaceAll("\u200b", "").trim().split("\n");
    assert.equal(lines.at(-1), value, "steps show this call's argument");
    const reports = await page.evaluate(() => stepsMeasured.splice(0));
    assert.deepEqual(reports, [(await steps.boundingBox()).height], "one resize report for this call");
  }
}

// While a paste is being checked, the previous answer can still be visible.
// Start each gesture on the expected answer to this program.
async function programSample(page, expected) {
  await page.waitForFunction(want => {
    const value = document.querySelector(".program-value .sample .value");
    return value && !value.closest(".cell.running") &&
      value.innerText.replaceAll(/\s|\u200b/g, "") === want;
  }, expected.replaceAll(/\s/g, ""));
  return page.locator(".program-value .sample").first();
}

// Only the switch hides the final value. Leaving it returns the next key to the source.
async function valueSwitch(page) {
  await scratch(page, "1", "1");
  const toggle = page.locator("#dynamics .dyn-glyph");
  const sample = await programSample(page, "1");
  await toggle.click();
  await settle(page);
  assert.match(await toggle.getAttribute("title"), /^Show/);
  assert.equal(await sample.count(), 0, "switch off");
  await toggle.click();
  await programSample(page, "1");
  let number = "1";
  for (const key of ["Escape", "Control+ArrowUp"]) {
    await sample.locator(".value").first().click();
    await settle(page);
    assert(await sample.evaluate(el => el.closest(".live-offside").matches(":focus")));
    await page.keyboard.press(key);
    await settle(page);
    assert.match(await toggle.getAttribute("title"), /^Hide/);
    assert(await sample.isVisible(), key + " keeps the value visible");
    assert(await code(page).evaluate(el => el.closest(".code-editor").matches(":focus")));
    await page.keyboard.press("End");
    await page.keyboard.press("2");
    number += "2";
    await programSample(page, number);
  }
}

// A pin survives the switch. Its display and Escape must follow its new role.
async function pinnedValue(page) {
  await scratch(page, "let f = fun x -> x + 1 in f(8)", "8");
  const sample = await programSample(page, "9");
  await sample.locator(".value").click();
  await page.keyboard.press("p");
  await settle(page);
  const toggle = page.locator("#dynamics .dyn-glyph");
  const after = page.locator(".refractors .after-code");
  const inline = page.locator(".offside-wrapper .sample .value");
  const drawer = page.locator(".below-wrapper:not(.program-value) .sample .value");
  await toggle.click();
  await drawer.click();
  await page.keyboard.press("Escape");
  await settle(page);
  assert(await inline.isVisible(), "Escape folds the manual pin back onto its line");
  await toggle.click();
  await after.waitFor({state: "attached"});
  await settle(page);
  assert(await sample.isVisible(), "the inline pin becomes the final value without a caret move");
  assert.equal((await sample.locator(".value").innerText()).replaceAll("\u200b", ""), "9");
  await toggle.click();
  await after.waitFor({state: "detached"});
  assert(await inline.isVisible(), "switching off restores the inline pin");
  await toggle.click();
  await programSample(page, "9");
}

// innerText sees the browser's handling of spaces as well as the printed text.
async function literalTitle(page) {
  const source = '"a  b"';
  await scratch(page, source, source);
  const sample = await programSample(page, source);
  await sample.locator(".value").first().click({button: "right"});
  await showSteps(sample).click();
  const title = page.locator(".steps-drawer .steps-bar-expr");
  await title.waitFor();
  await settle(page);
  assert.equal(await title.innerText(), source, "spaces in the visible literal");
  assert.equal(await title.getAttribute("title"), source, "spaces in the tooltip");
}

// A key pressed in stepper settings belongs to the modal. It can neither
// edit the program behind it nor close the drawer with the modal.
async function stepSettings(page) {
  await scratch(page, "1 + 2", "2");
  const sample = await programSample(page, "3");
  await sample.locator(".value").first().click({button: "right"});
  await showSteps(sample).click();
  const steps = page.locator(".steps-drawer");
  const settings = steps.locator(".settings-modal");
  const gear = steps.getByTitle("Stepper settings", {exact: true});
  await gear.click();
  await settings.waitFor();
  await settle(page);
  const toggle = settings.locator(".toggle-switch").first();
  const checked = () => toggle.evaluate(e => e.classList.contains("active"));
  const before = await checked();
  for (const expected of [!before, before]) {
    await toggle.click();
    await settle(page);
    assert.equal(await checked(), expected, "stepper history changed");
  }
  await page.keyboard.press("8");
  await settle(page);
  assert.equal((await code(page).innerText()).replaceAll(/\s|\u200b/g, ""), "1+2", "typing in settings");
  await page.keyboard.press("Escape");
  await settle(page);
  assert.equal(await steps.count(), 1, "Escape in settings leaves steps open");
  assert.equal(await settings.count(), 0, "Escape closes settings");
  assert(await code(page).evaluate(e => e.closest(".code-editor").matches(":focus")),
    "return to the source after settings");
  await steps.locator(".steps-bar-close").click();
  await settle(page);
}

// The first Escape clears the selection in the focused editor. With only
// a caret left, the next one closes the steps and returns the keyboard.
async function escapeSteps(page) {
  await scratch(page, "1 + 2", "2");
  const steps = page.locator(".steps-drawer");
  const main = page.locator(".code-scroll > .code-editor").first();
  const press = async key => {
    await page.keyboard.press(key);
    await settle(page);
  };
  for (const manual of [false, true]) {
    if (manual) {
      await focus(page, "+");
      await press("Control+e");
    }
    const sample = manual ? page.locator(".projector:not(.after-code) .sample").first() :
      await programSample(page, "3");
    await sample.click({button: "right"});
    await showSteps(sample).click();
    await steps.locator(".step-output").first().waitFor();
    await settle(page);
    const editor = manual ? steps.locator(".code-editor").first() : main;
    const name = manual ? "step" : "source";
    await focusToken(page, editor.locator(":scope > .code-container > .code")
      .getByText("1", {exact: true}).first());
    assert(await editor.evaluate(e => e.matches(".selected:focus")), name + " took focus");
    const highlight = editor.locator(".selects > svg");
    await press("Control+a");
    assert(await highlight.count(), name + " has a selection");
    await press("Escape");
    assert.equal(await steps.count(), 1, "clearing the " + name + " selection leaves steps open");
    assert.equal(await highlight.count(), 0, name + " selection cleared");
    await press("Escape");
    assert.equal(await steps.count(), 0, name + " Escape closes steps");
    assert(await main.evaluate(e => e.matches(".selected:focus")), "ready to type in the source");
  }
}

// The new scratchpad must take keystrokes when the focused drawer disappears.
async function leaveDrawer(page) {
  for (const kind of ["proof", "steps"]) {
    if (kind === "proof") {
      await scratch(page, "theorem a = true in 1 + 2", "theorem");
    } else {
      await scratch(page, "1 + 2", "2");
      const sample = await programSample(page, "3");
      await sample.click({button: "right"});
      await showSteps(sample).click();
    }
    const drawer = page.locator("." + kind + "-drawer").first();
    await drawer.locator(".step-output").first().waitFor();
    await settle(page);
    const editor = drawer.locator(".code-editor").first();
    await focusToken(page, editor.locator(".token").first());
    assert(await editor.evaluate(e => e.matches(".selected:focus")), kind + " has focus");
    await page.locator("#slide-navigation select").first().hover();
    await page.getByTitle("Add New Code Scratchpad", {exact: true}).click();
    await settle(page);
    const main = page.locator(".code-scroll > .code-editor").first();
    assert(await main.evaluate(e => e.matches(".selected:focus")), kind + " gives the new scratchpad focus");
    await page.keyboard.type("42");
    await settle(page);
    assert.equal((await code(page).innerText()).replaceAll(/\s|\u200b/g, ""), "42", "typing reaches the new scratchpad");
  }
}

// Reflow the displayed code, leaving the expression, the viewport and
// (for a proof) the distance from the end of the drawer to the next line intact.
async function withWidths(page, area, subject, nextLine) {
  await settle(page);
  const code = area.locator(".code").first();
  const text = async () => (await code.innerText()).replaceAll(/\s|\u200b/g, "");
  const before = await text();
  const {top} = await position(page);
  const start = await code.boundingBox();
  const next = nextLine && await nextLine.boundingBox();
  const pitch = await page.locator("#font-specimen").evaluate(
    node => node.getBoundingClientRect().width);
  const measure = async columns => {
    await page.mouse.move(start.x + columns * pitch, start.y + 9);
    await settle(page);
    const box = await code.boundingBox();
    assert(box, subject + " remains visible");
    assert.equal(await text(), before, subject + " preserves the expression");
    near((await position(page)).top, top, subject + " scroll");
    if (next) {
      const after = await nextLine.boundingBox();
      near(after.y - next.y, box.height - start.height, "space reserved under the proof");
    }
    return box.height;
  };
  return drag(page, subject, start, measure);
}

async function drag(page, subject, start, measure) {
  await page.mouse.move(start.x + 5, start.y + 9);
  await page.keyboard.down("Shift");
  await page.mouse.down();
  try {
    const narrow = await measure(8);
    const wide = await measure(72);
    const folded = await measure(10);
    assert(narrow > wide && folded > wide, subject + " narrows, widens and narrows again");
    await page.mouse.up();
    near(await measure(50), folded, subject + " stays narrow after release");
    assert(!await page.evaluate(() => document.body.classList.contains("sample-resizing")),
      subject + " releases the pointer");
    return [narrow, wide, folded];
  } finally {
    await page.mouse.up();
    await page.keyboard.up("Shift");
  }
}

async function resizeDrawers({page, scrolls}) {
  await page.setViewportSize({width: 1024, height: 640});
  const list = "[" + Array.from({length: 15}, (_, i) => i + 11).join(", ") + "]";
  await scratch(page, list, "11");
  const sample = await programSample(page, list);
  const value = sample.locator(".value").first();
  scrolls.valueHeight = await withWidths(page, value, "value");
  // A tall value has a scrollport of its own. It must also stay in view.
  await page.setViewportSize({width: 420, height: 640});
  await value.evaluate(v => { v.closest(".code-scroll").scrollLeft = 10000; });
  await settle(page);
  assert(await value.evaluate(v => {
    const drawer = v.closest(".program-value"), box = v.closest(".code-scroll");
    const r = drawer.getBoundingClientRect(), pane = box.getBoundingClientRect();
    return box.scrollLeft > 0 && drawer.scrollHeight > drawer.clientHeight &&
      r.left >= pane.left - 1 && r.right <= pane.right + 1;
  }), "tall value and its scrollbar stay in the pane");
  await page.setViewportSize({width: 1024, height: 640});
  await settle(page);
  await value.click({button: "right", position: {x: 4, y: 5}});
  await showSteps(sample).click();
  const step = page.locator(".steps-drawer .step-output").first();
  await step.waitFor();
  scrolls.stepHeight = await withWidths(page, step, "step");
  await refit(page, page.locator(".steps-drawer").first());
  await page.locator(".steps-bar-close").first().click();
  await settle(page);
  await scratch(page, "theorem a = 11 + 22 + 33 + 44 == 110 in\n1", "theorem");
  const proof = page.locator(".proof-drawer .step-output").first();
  await proof.waitFor();
  const last = page.locator(".code-scroll > .code-editor > .code-container > .code")
    .first().getByText("1", {exact: true}).last();
  scrolls.proofHeight = await withWidths(page, proof, "proof", last);
  // The worker's acknowledgement can arrive a paint before its result.
  // Read every frame, including the ones a final screenshot would miss.
  // Dragging the proof may have selected its editor.
  await focusToken(page, last);
  await page.evaluate(() => {
    const positions = [];
    let frame;
    const mark = () => {
      const box = document.querySelector(".proof-drawer")?.getBoundingClientRect();
      positions.push([box?.top, box?.height, document.querySelector("#caret")?.getBoundingClientRect().top]);
      frame = requestAnimationFrame(mark);
    };
    mark();
    window.proofFrames = () => { cancelAnimationFrame(frame); return positions; };
  });
  await page.keyboard.press("2");
  await programSample(page, "12");
  await settle(page);
  const paints = await page.evaluate(() => proofFrames());
  assert(paints.length > 1 && paints[0].every(Number.isFinite), "measure the proof and caret");
  for (const paint of paints) assert.deepEqual(paint, paints[0], "proof and caret stay put while typing");
  scrolls.proof = paints[0];
}

// Fitting a drawer's controls to a new pane must not cause a second page pass.
async function refit(page, drawer) {
  const {width, height} = page.viewportSize();
  const start = await page.evaluate(() => layout.calls.length);
  for (const w of [width - 160, width]) {
    await page.setViewportSize({width: w, height});
    await settle(page);
    const edge = await drawer.evaluate(el =>
      el.querySelector(".steps-bar-controls").getBoundingClientRect().right -
      el.closest(".code-scroll").getBoundingClientRect().right);
    near(edge, 0, "drawer controls at the new edge");
  }
  const passes = await page.evaluate(start =>
    layout.calls.slice(start).filter(([, id]) => id === layout.owner).map(([f]) => f), start);
  assert(passes.length > 0, "measure after resize");
  assert.equal(passes.length, new Set(passes).size, "one page pass per frame while refitting a drawer");
}

// A trailing blank line and a proof on the last line both take space
// before the program value, even without a following source token.
async function afterCode(page) {
  for (const source of ["1\n\n", "theorem a = true in 1"]) {
    await scratch(page, source, "1");
    const value = (await programSample(page, "1")).locator(".value").first();
    if (source.includes("theorem")) await page.locator(".proof-drawer .step-output").first().waitFor();
    await settle(page);
    const {end, start, proof, text} = await value.evaluate(el => {
      const drawer = el.closest(".program-value");
      const area = drawer.closest(".code-container");
      return {
        end: area.querySelector(":scope > .code").getBoundingClientRect().bottom,
        start: drawer.getBoundingClientRect().top,
        proof: area.querySelector(".proof-drawer")?.getBoundingClientRect().bottom,
        text: el.getBoundingClientRect().top
      };
    });
    near(start, end, "the last value follows the code");
    if (source.includes("theorem")) {
      assert(text >= proof, "the last value clears the proof");
      await refit(page, page.locator(".proof-drawer").first());
    }
  }
}

// A card hangs into the row below the text. A drawer needs its own rows.
async function underCard(page) {
  const card = "^^card((Spades, Jack))";
  const main = page.locator(".code-scroll > .code-editor").first();
  const wrapper = main.locator(".below-wrapper:not(.program-value)");
  const next = main.locator(":scope > .code-container > .code").getByText("42", {exact: true});
  const check = async (name, selector = ".card-scene") => {
    await wrapper.waitFor();
    await settle(page);
    const c = await main.locator(selector).first().boundingBox();
    const {y} = await wrapper.boundingBox();
    // Only the content reserves rows. The wrapper adds a 2px transparent border.
    const {height} = await wrapper.locator(":scope > *").first().boundingBox();
    assert(c.y + c.height <= y, name + " must clear the projector");
    assert(y + height <= (await next.boundingBox()).y, name + " must leave the next line clear");
  };
  const paste = async (prefix, syntax = card) => {
    const text = prefix + " in\n42";
    await scratch(page, text, "42", text.replace(syntax, ""));
  };
  const box = '^^text("one\ntwo")';
  await paste("theorem a = true in let _ = " + box, box);
  await check("proof over two lines", ".projector.text");
  await paste("theorem a = true in let _ = " + card);
  await check("proof");
  await paste("let _ = " + card + " in let n = 1 + 2");
  const display = await probe(page, "+", 0);
  await display.focus();
  await settle(page);
  const before = await next.boundingBox();
  await page.keyboard.press("Control+ArrowDown");
  await check("probe");
  const sample = wrapper.locator(".sample").first();
  await sample.click({button: "right"});
  await showSteps(sample).click();
  await wrapper.locator(".steps-drawer").waitFor();
  await check("steps");
  await focus(page, "42");
  await page.keyboard.press("Escape");
  await settle(page);
  await wrapper.locator(".live-offside").focus();
  await settle(page);
  await page.keyboard.press("Control+ArrowUp");
  await settle(page);
  assert.equal(await wrapper.count(), 0, "all drawers closed");
  near((await next.boundingBox()).y, before.y, "card still reserves its own row");
}

// A card in the value has its own height, independent of the source projector.
async function cardValue(page) {
  const types = "type Suit = + Spades + Hearts in type Rank = + Jack + Ace in ";
  const pair = "(Spades, Jack)";
  for (const [prefix, expr, visible] of [
    ["", "^^card(" + pair + ")", ""],
    [types, pair, pair],
  ]) {
    await scratch(page, prefix + "let _ = ^^probe(" + expr + ") in\n999", "999",
      prefix + "let _ = " + visible + " in\n999");
    const main = page.locator(".code-scroll > .code-editor").first();
    const display = main.locator(".offside-wrapper .live-offside").first();
    await display.locator(".card-scene").first().waitFor();
    await display.focus();
    await settle(page);
    await page.keyboard.press("Control+ArrowDown");
    const card = main.locator(".below-wrapper .card-scene").first();
    await card.waitFor();
    await settle(page);
    const {y, height} = await card.boundingBox();
    const next = main.locator(":scope > .code-container > .code").getByText("999", {exact: true});
    assert(y + height <= (await next.boundingBox()).y, expr + " in the drawer covers 999");
  }
}

// The controls of a proof step hang below it. At the end of the code they
// must still be inside the box that clips the code.
async function proofControls(page) {
  for (const source of ["theorem a = true in 1", "theorem a = true in\n1"]) {
    await scratch(page, source, "theorem");
    const step = page.locator(".proof-drawer .step-output .code-editor").last();
    await step.waitFor();
    await settle(page);
    await focusToken(page, step.locator(".token").first());
    await page.keyboard.press("Control+a");
    await settle(page);
    const controls = page.locator(".proof-context-box");
    await controls.waitFor();
    for (const name of ["Assumptions", "Algebra"]) {
      const before = await controls.boundingBox();
      await controls.getByText(name).click();
      await settle(page);
      const open = await controls.boundingBox();
      assert(open.height > before.height, name + " opens");
      const end = await controls.evaluate(el => {
        el.scrollIntoView({block: "end"});
        const r = el.getBoundingClientRect();
        return {shown: el.contains(document.elementFromPoint(r.left + 3, r.bottom - 3)),
          below: r.bottom - el.closest(".code-scroll").getBoundingClientRect().bottom};
      });
      assert(end.below <= 0 && end.shown, name + " is cut off " + end.below + "px under " + source);
      await controls.getByText(name).click();
      await settle(page);
    }
  }
}

// A proof two lines high keeps exactly two lines reserved, even on the first new font.
async function drawerFont(page) {
  await scratch(page, "theorem a = true in\n1", "theorem");
  const proof = page.locator(".proof-drawer").first();
  await proof.waitFor();
  await settle(page);
  await proof.evaluate(drawer => {
    const specimen = document.getElementById("font-specimen");
    const code = drawer.closest(".code-container").querySelector(":scope > .code");
    const sizes = [];
    const height = el => el.getBoundingClientRect().height;
    const observer = new ResizeObserver(() =>
      sizes.push([height(specimen), height(drawer), height(code)]));
    observer.observe(code);
    observer.observe(drawer);
    window.drawerSizes = () => { observer.disconnect(); return sizes; };
  });
  for (const n of [18, 10, 13]) {
    await page.evaluate(n => document.documentElement.style.setProperty("--base-font-size", n + "pt"), n);
    await settle(page);
  }
  const sizes = await page.evaluate(() => {
    document.documentElement.style.removeProperty("--base-font-size");
    return drawerSizes();
  });
  assert(new Set(sizes.map(([row]) => row)).size >= 3, "exercise all three font sizes");
  for (const [row, drawer, code] of sizes) {
    assert.equal(code, 4 * row, "two source rows and two reserved rows at pitch " + row);
    assert.equal(drawer, 2 * row, "proof height at pitch " + row);
  }
}

// A short result stays visible beside the gutter at either end of
// a long line. The proof controls fit the same visible space.
async function panValue({page, scrolls}) {
  await page.setViewportSize({width: 370, height: 480});
  await scratch(page, 'theorem a = true in let _ = "abcdefghij" in 1', "1");
  const value = (await programSample(page, "1")).locator(".value").first();
  await page.locator(".proof-drawer .steps-bar-controls").first().waitFor();
  await settle(page);
  const box = page.locator(".code-scroll").first();
  const width = await box.evaluate(el => el.scrollWidth);
  const samples = [];
  for (const end of [false, true, false]) {
    await box.evaluate((el, end) => { el.scrollLeft = end ? el.scrollWidth : 0; }, end);
    await settle(page);
    const sample = await value.evaluate(v => {
      const pane = v.closest(".code-scroll");
      const numbers = pane.querySelector(".line-numbers")?.getBoundingClientRect();
      const right = pane.querySelector(".steps-bar-controls").getBoundingClientRect().right;
      const r = v.getBoundingClientRect();
      const hit = document.elementFromPoint(r.left + r.width / 2, r.top + r.height / 2);
      return {left: r.left, gutter: numbers?.right, hit: v.contains(hit), x: pane.scrollLeft,
        width: pane.scrollWidth, edge: right - pane.getBoundingClientRect().right};
    });
    assert.equal(sample.x > 0, end, "reach both ends of a wide line");
    assert(sample.hit && sample.left >= (sample.gutter ?? 0), "last value visible and clickable");
    near(sample.edge, 0, "controls at pane edge");
    near(sample.width, width, "scrolling preserves editor width");
    samples.push(sample.left);
  }
  for (const x of samples) near(x, samples[0], "scrolling leaves the short value in place");
  (scrolls.pan ??= []).push(samples);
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
  // The hand is open. Closing it and undoing retains keyboard focus.
  for (const key of ["ArrowRight", "ArrowLeft", "Control+ArrowUp", "Control+z", "Control+Shift+z"]) {
    await page.keyboard.press(key);
    await settle(page);
    if (key.endsWith("+z")) {
      const state = await position(page);
      assert.equal(!!state.drawer, key === "Control+z", key + " changes the drawer");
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

// Exercise the actual stacking order, including the text and expander.
async function diagramLinks(page) {
  await scratch(page, "let x = 1 in x", "let");
  await focus(page, "let");
  if (!await page.locator("#explain-this").count())
    await page.locator(".explain-this-button").first().click();
  const form = page.locator("#explain-this .syntactic-form");
  const highlights = page.locator(".code-editor.selected .color-highlights svg");
  for (const color of ["a", "b", "c"]) {
    const svg = form.locator("svg.highlight-code-" + color);
    const center = await svg.evaluate(el => {
      const r = el.getBoundingClientRect();
      const x = r.left + r.width / 2, y = r.top + r.height / 2;
      return {x, y, path: document.elementFromPoint(x, y) === el.querySelector("path"),
        events: getComputedStyle(el).pointerEvents};
    });
    assert(center.path, "painted center receives pointer for " + color);
    assert.equal(center.events, "none", "empty corners pass through");
    await page.mouse.move(center.x, center.y);
    await settle(page);
    assert.equal(await highlights.count(), 1);
    await page.mouse.move(0, 0);
    await settle(page);
    assert.equal(await highlights.count(), 0);
  }
  await form.locator(".highlight-a").first().hover();
  await settle(page);
  assert.equal(await highlights.count(), 1);
  await form.locator(".arrow").click();
  await settle(page);
  await form.locator(".specificity-options-menu .selected").click();
  await settle(page);
  await form.locator("svg.highlight-code-a path").click();
  await settle(page);
  assert.doesNotMatch(await form.innerText(), /^LET EXPRESSION/i);
  await focus(page, "let");
  assert.equal(await highlights.count(), 0, "a removed path must not leave a hover");
  await diagramKeyboard(page, form, highlights);
  await page.locator("#explain-this .header .toggle-switch").click();
  await settle(page);
  assert.equal(await highlights.count(), 3);
  await form.locator("svg.highlight-code-a path").click();
  await settle(page);
  await focus(page, "let");
  assert.equal(await highlights.count(), 3, "a jump preserves show all");
}

async function diagramKeyboard(page, form, highlights) {
  const links = form.locator("svg").getByRole("link");
  const names = await links.evaluateAll(nodes => nodes.map(el => el.getAttribute("aria-label")));
  assert.deepEqual(names.sort(), ["Jump to e_body", "Jump to e_def", "Jump to x"]);
  const definition = form.locator("svg.highlight-code-a path");
  const variable = form.locator(".explanation-contents .highlight-b").first();
  await definition.focus();
  await variable.hover();
  await page.mouse.move(0, 0);
  await settle(page);
  assert.equal(await highlights.and(page.locator(".highlight-code-a")).count(), 1,
    "leaving the variable restores the focused definition");
  await variable.hover();
  await definition.blur();
  await settle(page);
  assert.equal(await highlights.and(page.locator(".highlight-code-b")).count(), 1,
    "blurring the definition keeps the hovered variable");
  await page.mouse.move(0, 0);
  await settle(page);
  await links.first().focus();
  await settle(page);
  assert.equal(await highlights.count(), 1, "focus highlights the term");
  await links.first().hover();
  await page.mouse.move(0, 0);
  await settle(page);
  assert.equal(await highlights.count(), 1, "the pointer leaves, the focus stays");
  await links.first().hover();
  await links.first().blur();
  await settle(page);
  assert.equal(await highlights.count(), 1, "the focus leaves, the pointer stays");
  await page.mouse.move(0, 0);
  await settle(page);
  assert.equal(await highlights.count(), 0, "both have left");
  await links.first().focus();
  await links.first().blur();
  await settle(page);
  assert.equal(await highlights.count(), 0, "blur clears the highlight");
  await links.first().focus();
  await page.keyboard.press("Tab");
  await settle(page);
  assert(await links.nth(1).evaluate(el => el === document.activeElement));
  assert.equal(await highlights.count(), 1);
  await page.keyboard.press("Enter");
  await settle(page);
  assert.doesNotMatch(await form.innerText(), /^LET EXPRESSION/i);
  await focus(page, "let");
  assert.equal(await highlights.count(), 0, "keyboard jump clears focus highlight");
}

// The palette backdrop must not take clicks or wheel events meant for a
// deduction that is wider and taller than the space above the search box.
async function scrollPreview(page, preview) {
  await page.setViewportSize({width: 240, height: 400});
  await settle(page);
  const overflow = await preview.evaluate(el =>
    [el.scrollWidth - el.clientWidth, el.scrollHeight - el.clientHeight]);
  assert(overflow.every(n => n > 0), "exercise both preview scrollbars");
  await preview.hover();
  await page.mouse.wheel(1000, 1000);
  await page.waitForFunction(() => {
    const el = document.querySelector(".hover-rule-spec");
    return el && el.scrollLeft + el.clientWidth >= el.scrollWidth - 1 &&
      el.scrollTop + el.clientHeight >= el.scrollHeight - 1;
  });
  await page.mouse.down();
  await page.mouse.up();
  await frames(page);
  assert(await preview.isVisible(), "clicking the preview must not close the palette");
  await page.keyboard.press("Backspace");
  assert.equal(await page.locator("#ninja-keys-rules #search").inputValue(),
    "T-LetAn", "typing after a preview click still filters rules");
}

// Both rules have three premises. At normal size the conclusion should fit.
async function rulePreview(page) {
  await page.setViewportSize({width: 1280, height: 720});
  await page.locator(".mode-name select").selectOption("Scratch");
  await page.getByTitle("Add New Derivation Scratchpad").dispatchEvent("mousedown");
  const preview = page.locator(".hover-rule-spec");
  const search = page.locator("#ninja-keys-rules #search");
  for (const [set, rule] of [["PropositionalLogic", "Or-E"], ["RecursiveALFA", "T-LetAnn"]]) {
    await page.selectOption(".rule-set-select", {label: set});
    await settle(page);
    await page.getByText("Switch Rule", {exact: true}).first().evaluate(e => e.click());
    await search.fill(rule);
    await preview.locator(".deduction-prems > .drv-explainthis").nth(2).waitFor();
    await settle(page);
    await preview.locator(".deduction-concl").waitFor();
    assert(await preview.evaluate(el =>
      el.scrollHeight <= el.clientHeight && el.scrollWidth <= el.clientWidth),
      rule + " conclusion fits at 1280x720");
    if (rule === "T-LetAnn") await scrollPreview(page, preview);
    await page.keyboard.press("Escape");
    await preview.waitFor({state: "detached"});
  }

  // An incomplete search pattern used to break both filtering and Escape.
  await page.getByText("Switch Rule", {exact: true}).first().evaluate(e => e.click());
  await preview.waitFor();
  await search.fill("?");
  await preview.waitFor({state: "detached"});
  assert.equal(await search.inputValue(), "?");
  await page.keyboard.press("Escape");
  await search.waitFor({state: "hidden"});
}

// Reproduce a result cell's isolation with a panel overlapping the menu.
async function editorMenu(page) {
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

async function run(url, check) {
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM || "/usr/bin/chromium"});
  try {
    const h = await harness(browser, url, check);
    if (process.argv[3] === "--diagram") {
      await diagramLinks(h.page);
      assert.deepEqual(h.errors, [], "page errors");
      return;
    }
    if (check) await statementClicks(h.page);
    await editing(h);
    await fontAndScroll(h);
    await samples(h);
    await scrolledDrawer(h);
    await one(h);
    await rows(h);
    await cells(h);
    await firstFit(h);
    await undoDrawer(h);
    await slides(h);
    if (check) {
      await breadcrumbs(h.page);
      await editorMenu(h.page);
      await h.page.setViewportSize({width: 900, height: 700});
      await switchCalls(h.page);
      await valueSwitch(h.page);
      await pinnedValue(h.page);
      await literalTitle(h.page);
      await escapeSteps(h.page);
      await stepSettings(h.page);
      await underCard(h.page);
      await cardValue(h.page);
      await resizeDrawers(h);
      await afterCode(h.page);
      await proofControls(h.page);
      await drawerFont(h.page);
      await panValue(h);
      await firstFit(h, true);
      await panValue(h);
      await pageEnd(h.page);
      await menuAtPointer(h.page);
      await tinyPane(h);
      await h.page.setViewportSize({width: 900, height: 700});
      await leaveDrawer(h.page);
      await numberSidebar(h.page);
      await rulePreview(h.page);
    }
    const stats = await h.page.evaluate(() => {
      const {calls, owner, displays, bar, outside, duplicate} = layout;
      const passes = calls.filter(a => a[1] === owner).map(a => a[0]);
      return {passes: passes.length, frames: new Set(passes).size,
        displays, bar, outside, duplicate};
    });
    console.log(check ? "branch" : "dev", browser.version(),
      JSON.stringify({counts: h.counts, scroll: h.scrolls, stats, errors: h.errors}));
    if (check) {
      assert(stats.passes && stats.displays, "exercise the page observer and display reads");
      assert.equal(stats.frames, stats.passes, "one page pass per frame");
      assert(stats.bar > 0, "exercise the bar measurement");
      assert.equal(stats.outside, 0, "measure displays and bar only after layout");
      assert.equal(stats.duplicate, 0, "one read per display and bar per frame");
      // The preview left Scratch on a derivation. Copy exercises the code editor.
      await h.page.getByTitle("Add New Code Scratchpad").dispatchEvent("mousedown");
      await emptyCopy(h.page);
      await fallbackCopy(h.page);
      await lateCopy(h.page);
      await nativeCopy(h.page);
      // Last, since it takes control of this page's clock and clipboard.
      await copyNotice(h.page);
    }
    assert.deepEqual(h.errors, [], "page errors");
    return {counts: h.counts, scroll: h.scrolls};
  } finally {
    await browser.close();
  }
}

// Inline numeric prose must stay readable even when its heading is shortened.
async function numberSidebar(page) {
  await page.setViewportSize({width: 1250, height: 740});
  const n = "1234567890".repeat(5);
  for (const sort of ["Pat", "Exp"]) {
    await scratch(page, sort === "Pat" ? "fun " + n + " -> ?" : n, n);
    if (!await page.locator("#explain-this").isVisible())
      await page.locator(".explain-this-button").first().click();
    await code(page).getByText(n, {exact: true}).first().click({position: {x: 3, y: 7}});
    await settle(page);
    const section = page.locator("#explain-this .syntactic-form").first();
    assert.equal(await section.locator(".token." + sort).first().innerText(),
      n.slice(0, 16) + "…" + n.slice(-15));
    assert((await section.innerText()).includes(n), sort + " prose gives the full value");
    assert(await section.evaluate(e => e.scrollWidth <= e.clientWidth),
      sort + " explanation fits the sidebar");
  }
}

async function main() {
  const [url, dev] = process.argv.slice(2);
  assert(url, "node test/layout_browser.js URL [LAYOUT_URL]");
  if (dev === "--diagram") return run(url, true);
  const [branch, base] = await Promise.all([run(url, true), dev && run(dev, false)]);
  if (!dev) return;
  for (const [name, keys] of Object.entries(branch.counts)) {
    assert.equal(keys.length, base.counts[name].length, name);
    keys.forEach((n, i) => assert(n <= base.counts[name][i],
      name + " key " + i + " used " + n + " layouts against " + base.counts[name][i]));
  }
  for (const group of ["typing", "samples", "rows", "cells"]) {
    assert.deepEqual(branch.scroll[group], base.scroll[group], group + " scrolled place");
  }
}
main().catch(e => { console.error(e); process.exitCode = 1; });
