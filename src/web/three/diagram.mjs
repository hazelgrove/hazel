import { modifiers } from "./pick.mjs";

const names = new Set(("x y r rx ry x1 x2 width height transform fill stroke stroke-width stroke-dasharray " +
  "text-anchor font-size font-weight class role tabindex aria-label aria-pressed aria-hidden " +
  "pointer-events data-id data-pick data-moving d opacity viewBox").split(" "));
function apply(node, attrs) {
  for (let p = attrs; p; p = p.t) {
    const {name,value} = p.h;
    if (!names.has(name)) throw Error("Invalid SVG attribute");
    if ((name === "fill" || name === "stroke") && !/^(none|transparent|var\(--tree-[a-z]+\))$/.test(value))
      throw Error("Invalid SVG paint");
    if (value === "") node.removeAttribute(name);
    else node.setAttribute(name, value);
  }
}
function mount(canvas, scene, old) {
  const nodes = new Map();
  function draw(parent, list) {
    for (let p = list; p; p = p.t) {
      if (p.h.c === "Literal") {
        parent.append(document.createTextNode(p.h.v));
        continue;
      }
      const {tag,key,source,attrs,children} = p.h.v;
      if (!source && !/^(g|title|text|circle|rect|ellipse|line|path)$/.test(tag)) throw Error("Invalid SVG tag");
      const node = source ? old.get(source) : document.createElementNS(canvas.namespaceURI, tag);
      if (key) nodes.set(key, node);
      apply(node, attrs);
      draw(node, children);
      parent.append(node);
    }
  }
  canvas.replaceChildren();
  apply(canvas, scene.attrs);
  draw(canvas, scene.elements);
  return nodes;
}

export function diagram(root, ask, signal) {
  const panel = root.querySelector("section");
  const canvas = panel.querySelector("svg");
  let frame, nodes;
  return after => {
    cancelAnimationFrame(frame);
    panel.querySelector("b").textContent = after.heading;
    panel.querySelector("header span").textContent = after.spec.caption;
    panel.querySelector("footer").textContent = after.spec.guide;
    panel.setAttribute("aria-label", after.spec.instructions);
    const reduced = matchMedia("(prefers-reduced-motion: reduce)").matches;
    nodes = mount(canvas, ask("Align", {after, reduced}), nodes);
    function draw(now) {
      if (!canvas.isConnected || signal.aborted) return;
      const sample = ask("Animate", {now, reduced});
      apply(canvas, sample.attrs);
      for (let p = sample.updates; p; p = p.t) apply(nodes.get(p.h.key), p.h.attrs);
      if (sample.remove) {
        nodes.get(sample.remove).remove();
        for (const [id,node] of nodes) if (!node.isConnected) nodes.delete(id);
      }
      if (sample.again) frame = requestAnimationFrame(draw);
    }
    draw(performance.now());
  };
}

// Scope captured keys before they reach the slide, even for a custom callback.
export function navigation(root, ask, signal) {
  const panel = root.parentElement;
  const area = root.querySelector("section");
  const svg = area.querySelector("svg");
  area.tabIndex = 0;
  let focus = false;
  function listen(node, events, capture = false) {
    for (const [name, kind] of Object.entries(events)) node.addEventListener(name, e => {
      if (node === window && capture && !panel.contains(document.activeElement)) return;
      const target = node === svg && e.target.closest?.("[data-id],[data-pick]");
      const tag = target && svg.contains(target) ? target.dataset : {};
      const reply = ask("Input", {c:"Navigate", v:{kind:{c:kind}, focus,
        id:tag.id ?? tag.pick ?? "", key:e.key ?? "", repeated:!!e.repeat, modifiers:modifiers(e),
        device:e.pointerType ?? "", inside:node === panel && panel.contains(e.relatedTarget)}});
      if (reply?.focus) area.focus({preventScroll:true});
      if (!reply?.cancel) return;
      e.preventDefault();
      if (reply.immediate) e.stopImmediatePropagation();
      else e.stopPropagation();
    }, {signal, capture});
  }
  listen(svg, {click:"Click", keydown:"KeyDown", pointerover:"PointerOver", pointerleave:"PointerLeave"});
  listen(window, {keydown:"PressKey", keyup:"ReleaseKey"}, true);
  listen(window, {blur:"WindowBlur"});
  listen(panel, {focusout:"PanelExit"});
  listen(root, {pointerdown:"SurfacePress"}, true);
  return {configure(enabled) { focus = enabled; }};
}
