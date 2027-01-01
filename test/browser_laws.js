"use strict";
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
    const marks = kind => all(e, "." + kind + " .shard", m =>
      [m.style.left, m.style.top, m.style.width, m.style.height, m.getAttribute("viewBox")]);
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

module.exports = {laws, noError};
