const names = new Set(("x y r rx ry x1 x2 width height transform fill stroke stroke-width stroke-dasharray " +
  "text-anchor font-size font-weight class role tabindex aria-label aria-pressed aria-hidden " +
  "pointer-events data-id data-pick data-moving d opacity").split(" "));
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

export function diagram(root, ask) {
  const panel = root.querySelector("section");
  const canvas = panel.querySelector("svg");
  let nodes;
  return after => {
    panel.querySelector("b").textContent = after.heading;
    panel.querySelector("header span").textContent = after.spec.caption;
    const reduced = matchMedia("(prefers-reduced-motion: reduce)").matches;
    nodes = mount(canvas, ask("Align", {after, reduced}), nodes);
    function draw(now) {
      const sample = ask("Animate", {now, reduced});
      apply(canvas, sample.attrs);
      for (let p = sample.updates; p; p = p.t) apply(nodes.get(p.h.key), p.h.attrs);
      if (sample.remove) {
        nodes.get(sample.remove).remove();
        for (const [id,node] of nodes) if (!node.isConnected) nodes.delete(id);
      }
      return sample.again;
    }
    return draw(performance.now()) ? draw : undefined;
  };
}
