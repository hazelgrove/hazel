"use strict";
const omitKnown = !process.env.BROWSER_KNOWN;
const {isDeepStrictEqual} = require("node:util");

function requireThat(property, actual, expected) {
  if (!isDeepStrictEqual(actual, expected))
    throw Object.assign(new Error(property), {property, actual, expected});
}

// No evaluation marks remain after the last calculation and reply.
function finished(pending) {
  requireThat("finished", pending, []);
}

// Loading the same program anew gives the same text, holes, diagnostics and results.
function freshLoad(edited, loaded) {
  requireThat("freshLoad", edited, loaded);
}

// The browser and Hazel report no crashes, including errors caught during rendering.
function noError(errors) {
  requireThat("noError", errors, []);
}

// Replacing the editor contents by typing one digit displays that digit.
function takesInput(text, digit) {
  requireThat("takesInput", text, digit);
}

// The caret's insertion point and its whole text row fit in the pane after a key.
function caretVisible(after) {
  if (!after?.visible) requireThat("caretVisible", after, "visible caret");
}

// Inserting a character on a fully visible row leaves that row in place.
function typingStays(before, after) {
  if (before?.visible && !before.selection && before.row === after.row)
    requireThat("typingStays", after.scroll, before.scroll);
}

function caret() {
  const main = document.querySelector("#main");
  const el = main.querySelector(".code-editor.selected #caret");
  if (!el) return null;
  const box = el.closest(".code-scroll");
  const gutter = box?.querySelector(".line-numbers")?.getBoundingClientRect();
  const pane = main.getBoundingClientRect();
  const bounds = box?.getBoundingClientRect() ?? pane;
  const r = el.getBoundingClientRect();
  // The caret SVG extends below the text by its shadow.
  const height = parseFloat(getComputedStyle(el.closest(".code-editor").querySelector(".code")).lineHeight);
  const y = r.top - pane.top, x = r.left - (gutter?.right ?? bounds.left);
  return {
    visible: y >= -1 && y + height <= pane.height + 1 && x >= -1 && r.left <= bounds.right + 1,
    scroll: main.scrollTop, row: el.style.top, x, y, height, pane: pane.height,
    selection: !!el.closest(".code-editor").querySelector(".shard.selected"),
  };
}

// #4182 moves a visible row just inside a ten-percent vertical margin.
// Keep checking visibility, and catch movement anywhere else.
function margin4182(before, after) {
  if (!before || !omitKnown) return false;
  const margin = before.pane / 10;
  return before.y < margin && after.scroll < before.scroll &&
      (after.scroll === 0 || Math.abs(after.y - margin) <= 1) ||
    before.y + before.height > before.pane - margin - 1 && after.scroll > before.scroll &&
      Math.abs(after.pane - after.y - after.height - margin) <= 2;
}

function afterKey(key, before, after) {
  caretVisible(after);
  if ((key.length === 1 || key === "Space") && !margin4182(before, after))
    typingStays(before, after);
}

// Read every editor separately, including repeated and empty results. Shards
// use coordinates relative to the code, independent of the viewport scroll.
function shown() {
  const all = (e, s, f) => Array.from(e.querySelectorAll(s), f);
  const main = document.querySelector("#main");
  const editor = e => {
    const code = e.querySelector(":scope > .code-container > .code");
    if (!code) throw new Error("Missing editor code");
    const text = code.cloneNode(true);
    for (const hole of text.querySelectorAll(".empty-hole")) hole.replaceWith("⬡");
    // The same outlines can be appended in a different order on reload.
    // Compare their locations, keeping repeated outlines at the same spot.
    const marks = kind => all(e, "." + kind + " .shard", m =>
      [m.style.left, m.style.top, m.style.width, m.style.height, m.getAttribute("viewBox")]).sort();
    return {text: text.textContent, errors: marks("errors"), warnings: marks("warnings")};
  };
  return {
    slide: document.querySelector("#slide-navigation select")?.value ??
      document.querySelector("#slide-navigation")?.innerText,
    editors: all(main, ".code-editor", editor),
    results: all(main, ".result,.error-msg,.theorem-status,.test-percent", r => [r.className, r.innerText]),
    totals: all(document, ".tab-status-indicator", e => e.title),
  };
}

function pending() {
  const title = document.querySelector(".title-cell")?.innerText;
  return Array.from(document.querySelectorAll(
    "#main :is(.result.pending,.status.pending,.incremental-pending,.test-percent.pending)"),
    e => [title, e.closest(".cell")?.querySelector("strong")?.innerText, e.getAttribute("class")]);
}

async function laws(page, probe, reload) {
  noError(page.errors);
  finished(await page.evaluate(pending));
  const edited = await page.evaluate(shown);
  takesInput(...await probe());
  await reload();
  noError(page.errors);
  finished(await page.evaluate(pending));
  freshLoad(edited, await page.evaluate(shown));
}

// A click selects the closest character boundary on the pointed row.
function nearestClick(point, caret) {
  const same = caret && Math.abs(caret.x - point.x) <= 1 && Math.abs(caret.y - point.y) <= 1;
  if (!same) requireThat("nearestClick", caret, point);
}

// With the shortcut modifier down, only the pointed reference is underlined.
function oneUnderline(actual, expected) {
  requireThat("oneUnderline", actual, expected);
}

// Clicking a reference puts the caret at the declaration on the same page.
function definition(actual, target) {
  if (!actual || actual.x < target.x - 1 || actual.x > target.right + 1 ||
      Math.abs(actual.y - target.y) > 1)
    requireThat("definition", actual, target);
}

// #3184 on dev tracks Meta alone for hover and omits module members.
function missingUnderline3184({underlined, expected, modifier, metaDown, kind}) {
  return omitKnown && !underlined.length && expected.length === 1 &&
    ((modifier === "Control" && !metaDown) || kind === "member");
}

function pointerLaws(observation) {
  const {underlined, expected, target, jumped} = observation;
  if (!missingUnderline3184(observation)) oneUnderline(underlined, expected);
  if (target) definition(jumped, target);
}

// Undoing each edit restores the starting program, redoing each restores the end.
function undoRedo(first, last, undone, redone) {
  requireThat("editsChangedCode", last !== first, true);
  requireThat("undo", undone, first);
  requireThat("redo", redone, last);
}

// Cutting a selection and pasting it back restores exactly the same code.
function cutPaste(first, cut, pasted) {
  requireThat("cutRemovedSelection", cut !== first, true);
  requireThat("cutPaste", pasted, first);
}

// Copy and cut at a bare caret preserve both source and clipboard.
function emptySelection(key, first, last, before, after) {
  if (!deletedDigit4187(key, first, last, after)) requireThat(key + "EmptyCode", last, first);
  if (!cleared4187(after)) requireThat(key + "EmptyClipboard", after, before);
}

// #4187 clears the clipboard. Inside the number, Cut also deletes the digit to the right.
const cleared4187 = after => omitKnown && after === "";
const deletedDigit4187 = (key, first, last, after) =>
  key === "cut" && cleared4187(after) && /^\d{3}\u200b$/.test(first) &&
  last === first.slice(0, 2) + "\u200b";

// Rows contain their contents. Wide code can scroll inside a narrower box.
function fitsRow(boxes) {
  requireThat("fitsRow", boxes.filter(b => b.overflow > 1), []);
}

// Where an item is visible, a hit in its middle reaches it or one of its children.
function uncovered(boxes) {
  requireThat("uncovered", boxes.filter(b => b.cover), []);
}

function boxes() {
  const main = document.querySelector("#main");
  const pane = main.getBoundingClientRect();
  const screen = {left: 0, top: 0, right: innerWidth, bottom: innerHeight};
  const result = [];
  function measure(selector, parent, clip = pane) {
    for (const el of document.querySelectorAll(selector)) {
      const r = el.getBoundingClientRect();
      if (!r.width || !r.height) continue;
      const row = parent ? el.closest(parent).getBoundingClientRect() : screen;
      const overflow = Math.max(0, row.left - r.left, r.right - row.right, row.top - r.top, r.bottom - row.bottom,
        el.closest(".induction-scrut") ? r.right - pane.right : 0);
      const x = r.left + r.width / 2, y = r.top + r.height / 2;
      const visible = x >= clip.left && x < clip.right && y >= clip.top && y < clip.bottom;
      const hit = visible && document.elementFromPoint(x, y);
      const wideProof = !!el.closest(".induction-scrut") && !el.querySelector(".code-scroll");
      result.push({selector, overflow, wideProof, cover: hit && !el.contains(hit) && hit.outerHTML.slice(0, 80)});
    }
  }
  // The context menu deliberately covers the code until dismissed.
  if (document.querySelector("#editor-context-menu")) {
    measure("#editor-context-menu", null, screen);
    return result;
  }
  measure("#main .cell-result > .result", ".cell-result");
  measure("#main .step-output", ".step-display");
  measure("#main .induction-scrut .inline-editor-wrapper", ".induction-scrut");
  measure("#main .offside-wrapper .live-offside", ".code-editor");

  measure("#main .quiver-chip-body", null);
  return result;
}

async function layout(page, required) {
  const seen = await page.evaluate(boxes);
  if (required && !seen.some(b => b.selector.includes(required)))
    requireThat("displayed", seen.map(b => b.selector), required);
  // #4186: the induction input lacks its own horizontal scroll box.
  fitsRow(seen.filter(b => !omitKnown || !b.wideProof));
  uncovered(seen);
}

module.exports = {laws, noError, caret, afterKey, nearestClick, pointerLaws,
  shown, undoRedo, cutPaste, emptySelection, layout};
