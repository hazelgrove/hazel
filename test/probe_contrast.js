// Run node test/probe_contrast.js with playwright-core and Chromium.
const assert = require("node:assert/strict");
const fs = require("node:fs");
const {pathToFileURL} = require("node:url");
const {chromium} = require("playwright-core");

// Test_ColorConfiguration checks these palettes against the Colors slide.
function themes() {
  const values = {};
  for (const row of fs.readFileSync("test/goldens/colors.tsv", "utf8").trimEnd().split("\n")) {
    const [theme, role, color] = row.split("\t");
    (values[theme] ??= {})["--" + role] = color;
  }
  assert.equal(Object.keys(values).length, 4);
  return values;
}

// Measure the browser's sRGB rendering of each pair, including faded text.
function measure() {
  const context = document.createElement("canvas").getContext("2d", {willReadFrequently: true});
  function luminance(color) {
    context.fillStyle = color;
    context.fillRect(0, 0, 1, 1);
    const [r, g, b] = Array.from(context.getImageData(0, 0, 1, 1).data, v => {
      const x = v / 255;
      return x <= 0.04045 ? x / 12.92 : ((x + 0.055) / 1.055) ** 2.4;
    });
    return 0.2126 * r + 0.7152 * g + 0.0722 * b;
  }
  return Array.from(document.querySelectorAll("[data-case]"), node => {
    const style = getComputedStyle(node, node.dataset.pseudo);
    for (let el = node; el; el = el.parentElement) {
      if ((el !== node && getComputedStyle(el).opacity !== "1") || getComputedStyle(el).filter !== "none")
        return [node.dataset.case, "unmeasured opacity or filter"];
    }
    let bg = style.backgroundColor;
    for (let el = node; bg === "rgba(0, 0, 0, 0)"; el = el.parentElement)
      bg = getComputedStyle(el).backgroundColor;
    context.globalAlpha = 1;
    context.clearRect(0, 0, 1, 1);
    const a = luminance(bg);
    context.globalAlpha = +style.opacity;
    const b = luminance(style.color);
    return [node.dataset.case, (Math.max(a, b) + 0.05) / (Math.min(a, b) + 0.05)];
  });
}

// SampleFocusBar and ProbeProj states, including entries omitted on short stacks.
function bar() {
  const entries = ["title", "breadcrumb-entry above", "breadcrumb-entry focused",
    "breadcrumb-entry unknown focused", "breadcrumb-entry below ghost",
    "breadcrumb-entry above unknown", "breadcrumb-entry below ghost unknown",
    "breadcrumb-separator", "breadcrumb-separator ghost", "breadcrumb-body ghost",
    "breadcrumb-ellipsis", "clear-all"];
  return `<div id="sample-focus-bar">${entries.map(c =>
    `<span class="${c}" data-case="${c}">x</span>`).join("")}</div>`;
}

function tables() {
  return `<div class="rich-drawer">
      <div class="rich-drawer-close" data-case="close">×</div>
      <div class="rich-sample live"><table class="table"><thead><tr>
        <th><span class="closure-nav-button" data-case="column">⋮</span></th>
        <th class="add-column-header" data-case="add">+</th>
        <th><span class="code"><span class="token Label" data-case="label">a</span></span></th>
      </tr></thead><tbody><tr><td><span class="code"><span class="token mono string-lit" data-case="cell">"x"</span></span></td></tr>
      <tr><td><span class="code"><span class="token mono string-lit" data-case="zebra">"y"</span></span></td></tr>
      </tbody></table></div>
      <div class="rich-sample"><table class="table"><tbody><tr>
        <td class="code"><span class="token Exp" data-case="preview">1</span></td>
      </tr></tbody><tfoot>
        <tr><td></td></tr>
        <tr class="rows-left-out"><td data-case="rows">+1 row</td></tr>
      </tfoot></table></div>
    </div>`;
}

function menu(place) {
  const token = (kind, text) =>
    `<span class="token mono ${kind}" data-case="${place} ${kind}">${text}</span>`;
  return `<div class="sample-context-menu dropdown-active">
    <div class="action-item" data-case="${place} action">Pin<span class="shortcut" data-case="${place} key">P</span></div>
    <div class="call-display" data-case="${place} call">f(<span class="code"><span class="code-text">
      ${token("Label", "a")}=${token("string-lit", '"x"')}</span></span>)</div>
    <div class="live-env"><div class="live-env-entry" data-case="${place} env">x =
      <span class="code"><span class="code-text">${token("explicit-hole", "?")}</span></span>
    </div></div>
  </div>`;
}

function drawer(mode) {
  const relations = ["focus", "off-focus", "unrelated", "tangent-before",
    "tangent-after", "related-before", "related-after"];
  return `<div class="projector probe"><div class="below-wrapper">
    <div class="live-offside drawer-mode ${mode}" tabindex="0">
    <div class="num-samples" data-case="count">2</div>
    <div class="sample-group" data-case="separator" data-pseudo="::after">
    ${relations.map(rel => `<div class="sample"><div class="value ${rel}">
      <div class="code"><span class="code-text"><span class="token mono Exp"
        data-case="${mode} ${rel}">2</span></span></div>
      </div></div>`).join("")}
    </div>
    <div class="ellipsis" data-case="ellipsis">⋯</div>
    <div class="empty-status" data-case="empty">∅</div>
    ${menu("drawer")}
    ${tables()}
    </div></div>
    <div class="offside-wrapper"><div class="live-offside ${mode}">${menu("inline")}</div></div>
    </div>`;
}

// Every call-path and drawer text must reach 4.5:1 on its actual background.
function unreadable(pairs) {
  return pairs.filter(([, ratio]) => !(ratio >= 4.5));
}

async function checkTheme(page, name, theme) {
  await page.evaluate(theme => {
    for (const [key, value] of Object.entries(theme))
      document.documentElement.style.setProperty(key, value);
  }, theme);
  const failures = [];
  for (const state of ["plain", "indicated", "keyboard"]) {
    await page.evaluate(state => {
      document.querySelector(".probe").classList.toggle("indicated", state !== "plain");
      const row = document.querySelector(".live-offside");
      if (state === "keyboard") row.focus(); else row.blur();
    }, state);
    const pairs = await page.evaluate(measure);
    assert(pairs.some(([key]) => key === "breadcrumb-entry focused"));
    assert(pairs.some(([key]) => key.endsWith(" focus")));
    for (const sample of ["inline string-lit", "inline explicit-hole", "zebra", "rows"])
      assert(pairs.some(([key]) => key === sample), sample);
    if (process.env.VERBOSE) console.log(name, state, JSON.stringify(pairs));
    failures.push(...unreadable(pairs).map(([key, ratio]) => [name, state, key, ratio]));
  }
  return failures;
}

// Hover each control without depending on the dimensions of the fixture.
async function hoverControls(page) {
  const session = await page.context().newCDPSession(page);
  await session.send("DOM.enable");
  await session.send("CSS.enable");
  const {root} = await session.send("DOM.getDocument");
  const {nodeIds} = await session.send("DOM.querySelectorAll", {
    nodeId: root.nodeId,
    selector: ".breadcrumb-entry, .breadcrumb-body, .clear-all, .action-item, " +
      ".rich-drawer-close, .closure-nav-button, .add-column-header, tbody tr"
  });
  for (const nodeId of nodeIds)
    await session.send("CSS.forcePseudoState", {nodeId, forcedPseudoClasses: ["hover"]});
  return session;
}

async function main() {
  const browser = await chromium.launch({executablePath: process.env.CHROMIUM || "/usr/bin/chromium"});
  try {
    const css = pathToFileURL("src/web/www/style.css").href;
    const page = await browser.newPage();
    await page.goto(css);
    const failures = [];
    for (const mode of ["Many", "Single"]) {
      await page.setContent(`<link rel="stylesheet" href="${css}">
        <style>* { transition: none !important }</style>${bar()}${drawer(mode)}`);
      const palettes = themes();
      for (const [name, theme] of Object.entries(palettes))
        failures.push(...await checkTheme(page, name, theme));
      const session = await hoverControls(page);
      for (const [name, theme] of Object.entries(palettes))
        failures.push(...await checkTheme(page, name + "-hover", theme));
      await session.detach();
    }
    assert.deepEqual(failures, [], "Readable probe text (at least 4.5:1)");
  } finally {
    await browser.close();
  }
}
main().catch(e => { console.error(e); process.exitCode = 1; });
