// Each side of the cursor gets its own horizontal interval. Subdivide it
// by visible terminal count so siblings never cross, even at the root fan.
export function layout(focus, up, down) {
  const items = [{ object: focus, x: 0, y: 0, size: 11 }];
  const links = [];
  for (const [side, sign, limit] of [["up", -1, up], ["down", 1, down]]) {
    const depth = 2 * limit + (focus.points ? 1 : 0);
    function measure(object, i) {
      const children = i === depth ? [] : object[side].map(child => measure(child, i + 1));
      const weight = children.reduce((sum, child) => sum + child.weight, 0) || 1;
      return { object, children, weight };
    }
    function place(tree, parent, i, left, width) {
      let start = left;
      for (const child of tree.children) {
        const span = width * child.weight / tree.weight;
        const mid = start + span / 2;
        const x = child.object.points ? parent.x * 0.24 + mid * 0.76 : mid;
        const y = sign * 178 * (1 - 0.77 ** i) / (1 - 0.77 ** depth);
        const item = { object: child.object, x, y,
          size: Math.min(9 * 0.84 ** (i - 1), span * 0.29, Math.abs(y - parent.y) * 0.38) };
        links.push([parent, item]);
        items.push(item);
        place(child, item, i + 1, start, span);
        start += span;
      }
    }
    place(measure(focus, 0), items[0], 1, -222, 444);
  }
  return { items, links };
}

function svg(tag, props, parent) {
  const el = document.createElementNS("http://www.w3.org/2000/svg", tag);
  for (const [key, value] of Object.entries(props)) el.setAttribute(key, value);
  parent.append(el);
  return el;
}

export function diagram(root, select) {
  const panel = document.createElement("section");
  panel.innerHTML = `<style>
    section {position:absolute;inset:0 0 0 50%;border-left:1px solid #cad4c6;
      font:13px system-ui;color:#244534;background:#fffef8;overflow:hidden}
    header {position:absolute;top:15px;left:18px;display:flex;align-items:center;gap:10px}
    header b {font-size:15px} header span {color:#57705e;font-size:12px}
    svg {position:absolute;top:50%;transform:translateY(-50%);width:100%;height:80%;left:0}
    footer {position:absolute;bottom:12px;left:0;right:0;text-align:center;font-size:12px;color:#526653}
    g[role] {cursor:pointer;outline:none} g[role]:is(:hover,:focus-visible) .glyph {stroke:#d35c16;stroke-width:3}
    </style><header><b></b><span></span></header>
    <svg viewBox="-230 -190 460 380" aria-label="Tree navigation"></svg>
    <footer>Choose a node ● or branch ◆ to center it</footer>`;
  root.append(panel);
  const canvas = panel.querySelector("svg");
  return (focus, up, down) => {
    const { items, links } = layout(focus, up, down);
    panel.querySelector("b").textContent = focus.kind;
    panel.querySelector("header span").textContent = (focus.id === "base" ? "" : focus.id + "   ·   ") + focus.up.length + " up  ·  " + focus.down.length + " down";
    canvas.replaceChildren();
    const base = items.find(i => i.object.id === "base");
    if (base) svg("path", { d: "M-224 " + base.y + "h448", stroke: "#c2bc9e", "stroke-dasharray":"4 5" }, canvas);
    const choose = (el, object) => el.addEventListener("click", event => {
      event.stopPropagation();
      select(object.id);
    });
    for (const [a, b] of links) {
      const edge = a.object.points ? a.object : b.object;
      const dy = (b.y - a.y) / 2;
      const d = `M${a.x},${a.y} C${a.x},${a.y+dy} ${b.x},${b.y-dy} ${b.x},${b.y}`;
      const color = edge === focus ? "#e76b21" : edge.down[0].point.y < 0 ? "#aa805e" : "#59906b";
      svg("path", { d, fill:"none", stroke:color, "stroke-width": Math.max(0.9,b.size * 0.37) }, canvas);
      const hit = svg("path", { d, fill:"none", stroke:"transparent", "stroke-width":10, cursor:"pointer" }, canvas);
      choose(hit, edge);
    }
    for (const { object, x, y, size: r } of items) {
      const selected = object === focus;
      const g = svg("g", { transform:`translate(${x},${y})`, role:"button", tabindex:0,
        "aria-label":object.kind + " " + object.id, "aria-pressed":selected, "data-id":object.id }, canvas);
      svg("title", {}, g).textContent = object.kind;
      if (selected) svg("circle", { r:18, fill:"#ffead1", stroke:"#f3b77b" }, g);
      svg("circle", {r:Math.max(6,r+3), fill:"transparent"}, g);
      const color = selected ? "#e25f16" : (object.point ?? object.down[0].point).y < 0 ? "#91603c" : "#206649";
      const props = {class:"glyph", stroke:color, fill:selected || object.points ? color : "#fffef8", "stroke-width":Math.min(2,r/2)};
      if (object.points) svg("rect", {...props, x:-r*.67,y:-r*.67,width:r*1.34,height:r*1.34,rx:r*.2,transform:"rotate(45)"},g);
      else if (object.kind === "Leaf") svg("ellipse",{...props,rx:r*.7,ry:r*1.3,transform:"rotate(35)",fill:selected?color:"#9ccf58"},g);
      else svg("circle",{...props,r,fill:object.kind==="Root tip"?color:props.fill},g);
      choose(g,object);
      g.addEventListener("keydown", event => {
        if (["Enter"," "].includes(event.key)) {
          event.preventDefault();
          event.stopPropagation();
          select(object.id);
        }
      });
    }
  };
}
