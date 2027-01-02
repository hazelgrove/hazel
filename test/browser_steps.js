"use strict";
const {execFileSync} = require("node:child_process");
const {launchBrowser, shortcut, primaryModifier} = require("./run_browser");
const {laws, noError, textAreaQuote4203, caret, afterKey, nearestClick, pointerLaws,
  shown, undoRedo, cutPaste, emptySelection, layout} = require("./browser_laws");
const shrink = require("./browser_shrink");
const url = process.argv[2];
const seed = Number(process.env.BROWSER_SEED ?? 4197);
const count = Number(process.env.BROWSER_COUNT ?? 48);
const first = Number(process.env.BROWSER_FIRST ?? 1);

// One stream of gestures independent of the QCheck program stream.
function random(seed) {
  let state = (seed + 2654435769) >>> 0;
  return n => {
    state = (Math.imul(1664525, state) + 1013904223) >>> 0;
    return Math.floor(state / 2 ** 32 * n);
  };
}

function sequence([source, name, item, proof], below) {
  const pick = xs => xs[below(xs.length)];
  const size = () => [620 + below(600), 300 + below(460)];
  const viewport = size();
  const view = () => pick([{wheel: below(600) - 250}, {resize: size()}, {click: below(50)}]);
  const times = f => Array.from({length: 2 + below(5)}, f);
  switch (below(8)) {
    case 3: {
      const kind = pick(["local", "member", "unbound"]);
      const ref = kind === "member" ? "Q." + name : name;
      const body = name === "T" ? "(1 : " + ref + ")" : ref;
      const binding = kind === "member" ? "module Q = { " + item + " }" : item;
      return {viewport, source: kind === "unbound" ? name.toLowerCase() : binding + " in " + body,
        steps: [{place: below(12)}, {hover: kind, name: kind === "unbound" ? name.toLowerCase() : name,
          side: pick([0.25, 0.75])}]};
    }
    case 4: return {viewport, source: String(100 + below(900)),
      steps: [{key: "ArrowLeft"}, {empty: pick(["copy", "cut"])}]};
    case 5: return {viewport, source, steps: below(2)
      ? [{history: times(() => pick(["x", "1", "2", "Space", "Enter"]))}]
      : [{cutPaste: true}]};
    case 6: {
      const display = pick(["menu", "bracket", "probe", "induction"]);
      return {viewport, source: display === "induction" ? proof : String(1 + below(99)),
        steps: [{resize: size()}, {display}]};
    }
    case 0: return {viewport, exercise: 1 + below(4), steps: times(view)};
    case 2: return {viewport, source: "\n".repeat(1 + below(3)) + below(10) + "\n".repeat(32),
      steps: [{click: 0, pause: true}, {fromTop: below(6)}, {key: String(below(10))}]};
    case 1: return {viewport, documentation: below(12),
      steps: times(() => below(3) ? view() : {slide: below(12)})};
  }
  // An undo before the first edit could undo setup and expose the previous case.
  const keys = ["1", "x", "Space", "Enter", "Backspace", "Delete", "ArrowLeft", "ArrowDown",
    "Shift+ArrowLeft", "Shift+ArrowRight", "Alt+f", ...["x", "c", "v"].map(shortcut)];
  const steps = times(() => ({...pick([view(), {drag: [below(30), below(30)]},
    {key: pick(keys)}, {key: pick(keys)}, {key: pick(keys)}]), pause: below(4) === 0}));
  return {viewport, source, steps: steps.flatMap(step =>
    ["x", "1"].includes(step.key) && !below(3)
      ? [step, {key: shortcut("z")}, {key: shortcut("Shift+z")}] : [step])};
}

const frames = page => page.evaluate(() => new Promise(done =>
  requestAnimationFrame(() => requestAnimationFrame(() => done()))));

async function settle(page) {
  // Playwright's action timeout is only a guard against a hung page.
  await page.waitForFunction(async () => {
    await document.fonts.ready;
    // Bonsai queues layout during rAF. Read after ResizeObserver has drained
    // it, in the task immediately following each paint.
    const channel = new MessageChannel();
    const painted = () => new Promise(done => {
      channel.port1.onmessage = done;
      requestAnimationFrame(() => channel.port2.postMessage(null));
    });
    for (let quiet = 0; quiet < 2;) {
      await painted();
      const moving = document.getAnimations().some(a =>
        a.playState === "running" && Number.isFinite(a.effect.getComputedTiming().endTime));
      quiet = window.hazelBusy() || moving ? 0 : quiet + 1;
    }
    channel.port1.close();
    channel.port2.close();
    return true;
  });
  const message = await page.evaluate(() => {
    return document.querySelector(".hsod,.error-msg")?.innerText ??
      (document.querySelector("#main") ? null : document.querySelector("#page")?.innerText);
  });
  if (message != null) page.errors.push(message);
  noError(page.errors);
}

async function mode(page, value) {
  await page.selectOption(".mode-name select", value);
  await page.focus("#page");
  await frames(page);
}

async function slide(page, index) {
  await page.selectOption("#slide-navigation select", {index});
  await page.focus("#page");
  await frames(page);
}

async function start(page, example) {
  const [width, height] = example.viewport;
  await page.mouse.move(0, 0);
  await page.setViewportSize({width, height});
  if (example.exercise) {
    await mode(page, "Exercises");
    await settle(page);
    const nav = page.locator("#slide-navigation");
    let at = parseInt(await nav.innerText());
    if (!Number.isInteger(at)) throw Error("Missing exercise number");
    while (at !== example.exercise) {
      const forward = at < example.exercise;
      await nav.locator(".icon").nth(forward ? -1 : 0).click();
      await settle(page);
      at += forward ? 1 : -1;
      if (parseInt(await nav.innerText()) !== at) throw Error("Exercise did not change");
    }
  } else if (example.documentation !== undefined) {
    await mode(page, "Documentation");
    await slide(page, example.documentation);
  } else {
    await mode(page, "Scratch");
    await page.locator("#main .code-editor").first().click({position: {x: 50, y: 10}});
    await frames(page);
    await page.keyboard.press(shortcut("a"));
    await frames(page);
    await page.evaluate(s => navigator.clipboard.writeText(s), example.source);
    await page.keyboard.press(shortcut("v"));
  }
  await settle(page);
}

async function point(page, index) {
  const tokens = page.locator("#main .code-editor:not(.drops-edits) .code-text .token");
  const n = await tokens.count();
  const el = n ? tokens.nth(index % n) : page.locator("#main .code-editor").first();
  await el.scrollIntoViewIfNeeded();
  const r = await el.boundingBox();
  return [r.x + r.width / 2, r.y + r.height / 2];
}

const tokensOf = page => page.locator("#main .code-editor").first().locator(".code-text .token");

// Positions relative to the code survive scroll and a change in gutter width.
function position(el) {
  const origin = el.closest(".code-container").querySelector(".code").getBoundingClientRect();
  const r = el.getBoundingClientRect();
  return {x: r.left - origin.left, right: r.right - origin.left, y: r.top - origin.top};
}

const insertion = page => page.locator("#main #caret").evaluate(position);

async function place(page, index) {
  const tokens = tokensOf(page);
  const token = tokens.nth(index % await tokens.count());
  await token.scrollIntoViewIfNeeded();
  const r = await token.boundingBox();
  const text = await token.innerText();
  const width = r.width / text.length;
  const at = index % 2 ? text.length - 0.25 : 0.25;
  const {x, y} = await token.evaluate(position);
  await page.mouse.click(r.x + width * at, r.y + r.height / 2);
  await settle(page);
  nearestClick({x: x + width * Math.round(at), y}, await insertion(page));
}

async function hover(page, {hover, name, side}) {
  const tokens = tokensOf(page);
  const names = tokens.filter({hasText: new RegExp("^" + name + "$")});
  const ref = names.last();
  const bound = hover !== "unbound";
  if (await names.count() !== (bound ? 2 : 1)) throw Error("Missing reference");
  const target = bound && await names.first().evaluate(position);
  const r = await ref.boundingBox();
  const x = r.x + r.width * side, y = r.y + r.height / 2;
  await page.mouse.move(0, 0);
  const modifier = primaryModifier;
  await page.keyboard.down(modifier);
  try {
    await page.mouse.move(x, y);
    await settle(page);
    const metaDown = await page.locator("#main .code-container.meta-down").count() > 0;
    const underlined = await tokens.evaluateAll(ts => ts.flatMap((e,i) =>
      getComputedStyle(e).textDecorationLine.includes("underline") ? [i] : []));
    const expected = bound ? [await ref.evaluate(e =>
      Array.from(e.closest(".code-editor").querySelectorAll(".code-text .token")).indexOf(e))] : [];
    await page.mouse.click(x, y);
    await settle(page);
    const jumped = await insertion(page);
    pointerLaws({underlined, expected, target, jumped, metaDown, modifier, kind: hover});
  } finally { await page.keyboard.up(modifier); }
}

const program = async page => (await page.evaluate(shown)).editors[0].text;

async function history(page, edits) {
  const first = await program(page);
  for (const key of edits) await page.keyboard.press(key);
  await settle(page);
  const last = await program(page);
  const repeat = async key => {
    for (const _ of edits) await page.keyboard.press(shortcut(key));
    await settle(page);
    return program(page);
  };
  undoRedo(first, last, await repeat("z"), await repeat("Shift+z"));
}

async function clipboard(page, empty) {
  const first = await program(page);
  if (!empty) {
    await page.keyboard.press(shortcut("a"));
    await frames(page);
  }
  const selected = await page.locator("#main .selects .selected").count() > 0;
  if (selected === !!empty) throw Error("Wrong selection before clipboard test");
  const read = () => page.evaluate(() => navigator.clipboard.readText());
  await page.evaluate(() => navigator.clipboard.writeText("clipboard before"));
  const before = await read();
  await page.keyboard.press(shortcut(empty === "copy" ? "c" : "x"));
  await settle(page);
  const cut = await program(page);
  if (empty) emptySelection(empty, first, cut, before, await read());
  else {
    await page.keyboard.press(shortcut("v"));
    await settle(page);
    cutPaste(first, cut, await program(page));
  }
}

async function display(page, kind) {
  switch (kind) {
    case "induction": {
      const token = page.locator(".theorems .step-output").first().locator(".token",
        {hasText: /^\($/}).nth(1);
      await token.scrollIntoViewIfNeeded();
      await settle(page);
      const r = await token.boundingBox();
      await page.mouse.click(r.x + r.width / 2, r.y + r.height / 2);
      await settle(page);
      await page.locator(".proof-button", {hasText: "Cases/Induction"}).click();
      break;
    }
    case "menu": await page.mouse.click(...await point(page, 0), {button: "right"}); break;
    case "bracket": await page.keyboard.type(" + ("); break;
    case "probe": await page.keyboard.press(shortcut("e")); break;
  }
  await settle(page);
  await layout(page, {induction: "induction-scrut", menu: "editor-context-menu",
    bracket: "quiver-chip", probe: "live-offside"}[kind]);
  if (kind === "menu") await page.keyboard.press("Escape");
}

async function perform(page, step) {
  let settled = false;
  if (step.display) { await display(page, step.display); settled = step.display !== "menu"; }
  if (step.history) { await history(page, step.history); settled = true; }
  if (step.cutPaste || step.empty) { await clipboard(page, step.empty); settled = true; }
  if (step.place !== undefined) { await place(page, step.place); settled = true; }
  if (step.hover) { await hover(page, step); settled = true; }
  if (step.key) { await page.keyboard.press(step.key); settled = false; }
  if (step.click !== undefined) { await page.mouse.click(...await point(page, step.click)); settled = false; }
  if (step.drag) {
    await page.mouse.move(...await point(page, step.drag[0]));
    await page.mouse.down();
    await page.mouse.move(...await point(page, step.drag[1]), {steps: 3});
    await page.mouse.up();
    settled = false;
  }
  if (step.slide !== undefined) { await slide(page, step.slide); settled = false; }
  if (step.resize) { await page.setViewportSize({width: step.resize[0], height: step.resize[1]}); settled = false; }
  if (step.fromTop !== undefined) {
    const {y} = await page.evaluate(caret);
    await page.mouse.move(120, 180);
    await page.mouse.wheel(0, Math.round(y - step.fromTop));
    await settle(page);
    settled = true;
  }
  if (step.wheel !== undefined) {
    await page.mouse.move(120, 180);
    await page.mouse.wheel(0, step.wheel);
    settled = false;
  }
  if (step.pause) { await settle(page); settled = true; }
  return settled;
}

// Choose an editable student cell even if the preceding click was in a result
// or the read-only prelude. Undo the probe before loading the saved program.
async function probe(page, example) {
  const cell = example.exercise
    ? page.locator("#main .cell").filter({has: page.locator(".cell-caption strong",
        {hasText: /^(Your Implementation|Lemmas \/ Scratch Space|Setup)$/i})})
    : page.locator("#main");
  const editor = cell.locator(".code-editor:not(.drops-edits)").first();
  await editor.click({position: {x: 42, y: 10}});
  await frames(page);
  const read = () => editor.locator(":scope > .code-container > .code").evaluate(
    e => e.textContent.replaceAll("\u200b", ""));
  const digit = await read() === "7" ? "8" : "7";
  await page.keyboard.press(shortcut("a"));
  await frames(page);
  await page.keyboard.press(digit);
  await settle(page);
  const actual = await read();
  await page.keyboard.press(shortcut("z"));
  await frames(page);
  return [actual, digit];
}

async function run(page, example) {
  try {
    await start(page, example);
    let settled = true;
    for (const [i, step] of example.steps.entries()) {
      const check = step.key && (!step.key.includes("+") || step.key.startsWith("Shift+Arrow"))
        && (step.pause || !example.steps[i + 1]?.key);
      const before = check && settled && await page.evaluate(caret);
      settled = await perform(page, step);
      if (check) {
        await settle(page);
        settled = true;
        const after = await page.evaluate(caret);
        afterKey(step.key, before, after);
      }
    }
    await settle(page);
    await layout(page);
    await laws(page, () => probe(page, example), async () => {
      // Editors.SwitchMode loads the saved program through Store.load just
      // as boot does, with new statics and a new worker request.
      const current = await page.inputValue(".mode-name select");
      await mode(page, "Tutorial");
      await mode(page, current);
      await settle(page);
    });
  } catch (e) {
    if (textAreaQuote4203(page.errors)) return {omitted: 4203};
    if (page.errors.length) return {property: "noError", actual: page.errors, expected: []};
    return e.property ? e : {property: "driver", actual: e.stack};
  }
}

async function open(browser) {
  const page = await browser.newPage({permissions: ["clipboard-read", "clipboard-write"]});
  page.errors = [];
  page.on("pageerror", e => page.errors.push(e.message));
  page.on("crash", () => page.errors.push("Page crashed"));
  page.on("console", msg => {
    if (msg.type() === "error" || /CrashHandling: Caught exception|ERROR: Exception/.test(msg.text()))
      page.errors.push(msg.text());
  });
  page.setDefaultTimeout(30000);
  await page.addInitScript(() => {window.__hazelBrowserTest = true});
  await page.goto(url);
  await page.waitForSelector("#page");
  await settle(page);
  return page;
}

function examples() {
  if (!Number.isSafeInteger(seed) || !Number.isSafeInteger(count) || count < 1)
    throw Error("Expected integer BROWSER_SEED and positive BROWSER_COUNT");
  if (process.env.BROWSER_REPLAY) return [JSON.parse(process.env.BROWSER_REPLAY)];
  if (!Number.isSafeInteger(first) || first < 1) throw Error("Expected positive BROWSER_FIRST");
  const end = first + count - 1;
  const sources = execFileSync(process.execPath, ["--require", "./test/idb_stub.js",
      "_build/default/test/browser_programs.bc.js", seed | 0, end], {
        encoding: "utf8", env: {...process.env, QCHECK_SEED: String(seed | 0)}, maxBuffer: 64e6,
      })
    .trim().split("\n").filter(s => s.startsWith('['));
  if (sources.length !== end) throw Error("Missing generated programs");
  const below = random(seed);
  return sources.map(s => sequence(JSON.parse(s), below)).slice(first - 1);
}

async function main() {
  console.log("BROWSER_SEED=" + seed);
  const cases = examples();
  const browser = await launchBrowser();
  try {
    const replay = async example => {
      const page = await open(browser);
      try { return await run(page, example); }
      finally { await page.context().close(); }
    };
    let page = await open(browser);
    for (const [i, example] of cases.entries()) {
      if (process.env.BROWSER_TRACE) console.log(first + i, JSON.stringify(example));
      const error = await run(page, example);
      if (!error) continue;
      if (error.omitted) {
        await page.context().close();
        page = await open(browser);
        continue;
      }
      if (process.env.BROWSER_TRACE) console.log("observed", JSON.stringify(error.actual)?.slice(0,500));
      console.error("FAIL", error.property, "sequence", first + i, JSON.stringify(example));
      await page.context().close();
      const {example:small, failure, unstable} = process.env.BROWSER_REPLAY || error.property === "driver"
        ? {example, failure:error} : await shrink(example, error, replay);
      if (unstable) console.error("Did not reproduce in a new page");
      const flags = process.env.BROWSER_KNOWN ? "BROWSER_KNOWN=1 " : "";
      console.error(flags + "BROWSER_REPLAY='" + JSON.stringify(small).replaceAll("'", "'\\''") +
        "' node test/run_browser.js random");
      console.error(failure.property, JSON.stringify({actual:failure.actual, expected:failure.expected}));
      process.exitCode = 1;
      return;
    }
    console.log("PASS", cases.length, "sequences");
  } finally { await browser.close(); }
}

main().catch(e => { console.error(e); process.exitCode = 1; });
