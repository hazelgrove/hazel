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
        const y = sign * 158 * (1 - 0.77 ** i) / (1 - 0.77 ** depth);
        const item = { object: child.object, x, y, span, side: i === 1 ? side : "",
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

// Spread each shared position along the visible links. Entering and
// departing subtrees start or finish at the nearest retained joint.
function anchors(items, links, other) {
  const neighbors = new Map(items.map(item => [item.object.id, []]));
  for (const { a, b } of links) {
    neighbors.get(a).push(b);
    neighbors.get(b).push(a);
  }
  const result = new Map(), queue = [];
  for (const id of neighbors.keys()) {
    if (other.has(id)) {
      result.set(id, other.get(id));
      queue.push(id);
    }
  }
  for (const id of queue) {
    const {x, y} = result.get(id);
    for (const next of neighbors.get(id)) {
      if (result.has(next)) continue;
      result.set(next, {x, y, size:0, opacity:0});
      queue.push(next);
    }
  }
  return result;
}

function motion(canvas, ask) {
  let previous, frame;
  const center = {x:0, y:0, size:0, opacity:0};
  return next => {
    cancelAnimationFrame(frame);
    const before = previous;
    previous = next;
    const positions = new Map();
    const targets = new Map(next.items.map(item => [item.object.id, item]));
    next.positions = positions;
    const animate = before && !matchMedia("(prefers-reduced-motion: reduce)").matches;
    canvas.toggleAttribute("data-moving", !!animate);
    const motions = [], lines = [...next.lines];
    const from = animate ? anchors(next.items, next.lines, before.positions) : targets;
    if (animate) {
      const to = anchors(before.items, before.lines, targets);
      const retiring = svg("g", {"pointer-events":"none", "aria-hidden":true}, canvas);
      canvas.prepend(retiring);
      for (const item of before.items) {
        const id = item.object.id;
        if (targets.has(id)) continue;
        const g = item.g;
        g.removeAttribute("data-id");
        g.removeAttribute("data-neighbor");
        g.removeAttribute("role");
        g.removeAttribute("aria-pressed");
        retiring.append(g);
        motions.push({item, start:before.positions.get(id), end:to.get(id) ?? center});
      }
      for (const link of before.lines) {
        if (targets.has(link.a) && targets.has(link.b)) continue;
        retiring.prepend(link.stroke);
        lines.push({...link, hit:null});
      }
      next.retiring = retiring;
    }
    for (const item of next.items) {
      motions.push({item, start:from.get(item.object.id) ?? center, end:item});
    }
    const duration = Math.max(1, Math.min(5000, ask("Appearance").duration));
    let startTime;
    function draw(now) {
      if (!canvas.isConnected) return;
      startTime ??= now;
      const u = animate ? Math.max(0, Math.min(1, (now - startTime) / duration)) : 1;
      const t = u*u*(3-2*u);
      const mix = (a, b) => a + t * (b - a);
      for (const {item, start, end} of motions) {
        const x = mix(start.x,end.x), y = mix(start.y,end.y);
        const size = mix(start.size,end.size);
        const opacity = mix(start.opacity ?? 1, end.opacity ?? 1);
        positions.set(item.object.id, {x,y,size,opacity});
        item.g.setAttribute("transform", `translate(${x},${y}) scale(${size/item.size})`);
        item.g.setAttribute("opacity", opacity);
      }
      for (const {a,b,stroke,hit} of lines) {
        const p = positions.get(a), q = positions.get(b);
        const mid = (p.y + q.y)/2;
        const d = `M${p.x},${p.y} C${p.x},${mid} ${q.x},${mid} ${q.x},${q.y}`;
        stroke.setAttribute("d", d);
        stroke.setAttribute("stroke-width", Math.max(0.8, Math.min(p.size,q.size)*0.37));
        stroke.setAttribute("opacity", Math.min(p.opacity,q.opacity));
        hit?.setAttribute("d", d);
      }
      if (next.ground) next.ground.setAttribute("transform", "translate(0," + positions.get("base").y + ")");
      if (u < 1) frame = requestAnimationFrame(draw);
      else {
        canvas.removeAttribute("data-moving");
        next.retiring?.remove();
        next.retiring = null;
        for (const id of positions.keys()) if (!targets.has(id)) positions.delete(id);
      }
    }
    draw(performance.now());
  };
}

export function diagram(root, select, preview, ask) {
  const panel = document.createElement("section");
  panel.innerHTML = `<style>
    section {position:absolute;inset:0 0 0 50%;border-left:1px solid var(--tree-line);
      font:13px system-ui;color:var(--tree-ink);background:var(--tree-paper);overflow:hidden}
    header {position:absolute;top:15px;left:18px;display:flex;align-items:center;gap:10px}
    header b {font-size:15px} header span {color:var(--tree-muted);font-size:12px}
    svg {position:absolute;top:50%;transform:translateY(-50%);width:100%;height:82%;left:0}
    footer {position:absolute;bottom:12px;left:0;right:0;text-align:center;font-size:12px;color:var(--tree-muted)}
    section:focus-within {outline:2px solid var(--tree-line);outline-offset:-2px}
    text {font-family:ui-monospace,monospace;paint-order:stroke;stroke:var(--tree-paper);stroke-width:2.5;stroke-linejoin:round}
    g[role] {cursor:pointer;outline:none} g[role]:is(:hover,:focus-visible) .glyph {stroke:var(--tree-purple);stroke-width:3}
    </style><header><b></b><span></span></header>
    <svg viewBox="-230 -190 460 380" aria-label="Tree navigation"></svg>
    <footer>↑ ↓ move one step · Add ← or → to choose a side</footer>`;
  root.append(panel);
  const canvas = panel.querySelector("svg");
  const transition = motion(canvas, ask);
  return (focus, up, down) => {
    const { items, links } = layout(focus, up, down);
    panel.querySelector("b").textContent = focus.kind;
    panel.querySelector("header span").textContent = (focus.id === "base" ? "" : focus.id + "   ·   ") + focus.up.length + " up  ·  " + focus.down.length + " down";
    preview();
    canvas.replaceChildren();
    const base = items.find(i => i.object.id === "base");
    const ground = base && svg("path", { d:"M-224 0h448", stroke:"var(--tree-line)", "stroke-dasharray":"4 5" }, canvas);
    const lines = [];
    const choose = (el, object) => {
      el.addEventListener("pointerenter", e => {
        if (e.pointerType !== "touch") preview(object.id);
      });
      el.addEventListener("pointerleave", () => preview());
      el.addEventListener("click", event => {
        event.stopPropagation();
        panel.focus({preventScroll:true});
        select(object.id);
      });
    };
    for (const [a, b] of links) {
      const edge = a.object.points ? a.object : b.object;
      const color = edge === focus ? "var(--tree-blue)" : edge.down[0].point.y < 0 ? "var(--tree-wood)" : "var(--tree-green)";
      const stroke = svg("path", {fill:"none",stroke:color}, canvas);
      const hit = svg("path", { fill:"none", stroke:"transparent", "stroke-width":10, cursor:"pointer" }, canvas);
      lines.push({a:a.object.id, b:b.object.id, stroke, hit});
      choose(hit, edge);
    }
    for (const item of items) {
      const {object, y, size:r, span = 444, side = ""} = item;
      const selected = object === focus;
      const depth = object.depth > 0 ? "+" + object.depth : String(object.depth);
      const label = object.id + (object.points ? "" : " " + depth);
      const g = svg("g", { role:"button", tabindex:-1, "data-neighbor":side,
        "aria-label":object.kind + " " + label, "aria-pressed":selected, "data-id":object.id }, canvas);
      svg("title", {}, g).textContent = object.kind + " " + label;
      if (selected) svg("circle", { r:18, fill:"var(--tree-halo)", stroke:"var(--tree-blue)" }, g);
      svg("circle", {r:Math.max(6,r+3), fill:"transparent"}, g);
      const color = selected ? "var(--tree-blue)" : (object.point ?? object.down[0].point).y < 0 ? "var(--tree-wood)" : "var(--tree-green)";
      const props = {class:"glyph", stroke:color, fill:selected || object.points ? color : "var(--tree-paper)", "stroke-width":Math.min(2,r/2)};
      if (object.points) svg("rect", {...props, x:-r*.67,y:-r*.67,width:r*1.34,height:r*1.34,rx:r*.2,transform:"rotate(45)"},g);
      else if (object.kind === "Leaf") svg("ellipse",{...props,rx:r*.7,ry:r*1.3,transform:"rotate(35)",fill:selected?color:"var(--tree-leaf)"},g);
      else svg("circle",{...props,r,fill:object.kind==="Root tip"?color:props.fill},g);
      if (!object.points) {
        const end = Math.abs(y) > 157;
        const narrow = span < 33;
        const font = selected ? 12 : Math.min(11, span / (narrow ? 1.55 : 3.7), end ? 11 : (span-1)/(.64*object.id.length));
        const color = selected ? "var(--tree-blue)" : "var(--tree-ink)";
        if (selected || span >= 110) {
          svg("text", {x:selected ? 23 : r+5, y:4, fill:color, "font-size":font,
            "font-weight":selected ? 700 : 500}, g).textContent = label;
        } else {
          const direction = Math.sign(y);
          const narrowEnd = narrow && end;
          const size = narrowEnd ? Math.min(font, 37 / (0.63 * label.length)) : font;
          if (narrowEnd) {
            svg("text", {transform:"rotate(90)", x:direction * (r + 3), y:size*.32,
              "text-anchor":direction > 0 ? "start" : "end", fill:color,
              "font-size":size},g).textContent = label;
          } else {
            const dy = direction * (r + 3 + size);
            for (const [line, value] of [object.id,depth].entries()) {
              svg("text", {x:0, y:dy + size*(line-.18), "text-anchor":"middle", fill:color,
                "font-size":size},g).textContent = value;
            }
          }
        }
      }
      item.g = g;
      choose(g,object);
      g.addEventListener("keydown", event => {
        if (["Enter"," "].includes(event.key)) {
          event.preventDefault();
          event.stopPropagation();
          panel.focus({preventScroll:true});
          select(object.id);
        }
      });
    }
    transition({items, lines, ground});
  };
}

// Defer a single vertical arrow until keyup so either half of a chord
// can arrive first. A chord never also emits a straight step on release.
export function navigation(root, select, ask) {
  const host = root.host;
  const panel = host.parentElement;
  const area = root.querySelector("section");
  area.tabIndex = 0;
  area.setAttribute("aria-label", "Tree cursor. Up or down to move, add left or right to choose a side.");
  const events = new AbortController();
  const options = { capture: true, signal: events.signal };
  let vertical, horizontal, moved;
  const reset = () => { vertical = horizontal = null; moved = false; };
  const step = () => {
    const side = vertical === "ArrowUp" ? "up" : "down";
    const neighbors = area.querySelectorAll('[data-neighbor="' + side + '"]');
    if (neighbors.length) {
      const i = ask("Navigate", {left: horizontal === "ArrowLeft", right: horizontal === "ArrowRight", count: neighbors.length});
      if (neighbors[i]) select(neighbors[i].dataset.id);
    }
    moved = true;
  };
  function handle(e) {
    if (!panel.contains(document.activeElement) || e.ctrlKey || e.altKey || e.metaKey || e.shiftKey) {
      reset();
      return;
    }
    if (!["ArrowUp","ArrowDown","ArrowLeft","ArrowRight"].includes(e.key)) return;
    e.preventDefault();
    e.stopImmediatePropagation();
    const straight = e.key === "ArrowUp" || e.key === "ArrowDown";
    if (e.type === "keyup") {
      if (e.key === vertical) {
        if (!moved) step();
        vertical = null;
      }
      if (e.key === horizontal) horizontal = null;
    } else if (straight) {
      vertical = e.key;
      moved = false;
      if (horizontal || e.repeat) step();
    } else if (!e.repeat) {
      horizontal = e.key;
      if (vertical && !moved) step();
    }
  }
  window.addEventListener("keydown", handle, options);
  window.addEventListener("keyup", handle, options);
  window.addEventListener("blur", reset, options);
  root.addEventListener("pointerdown", () => area.focus({preventScroll:true}), options);
  return () => events.abort();
}
