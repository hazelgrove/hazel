// Pass to Playwright's locator.evaluate before clicks or focus can scroll
// the Tree into view. Both panels must be reachable through the editor's
// clipping region after the first result and the code font settle.
module.exports = async function firstView(panel) {
  await document.fonts.ready;
  const frame = () => new Promise(resolve => requestAnimationFrame(resolve));
  await frame();
  await frame();
  for (const selector of ["canvas", "section svg"]) {
    const surface = panel.querySelector(selector);
    if (!surface) return null;
    const {x, y, width, height} = surface.getBoundingClientRect();
    const hit = document.elementFromPoint(x + width / 2, y + height / 2);
    if (!surface.contains(hit)) return null;
  }
  return performance.now();
};
