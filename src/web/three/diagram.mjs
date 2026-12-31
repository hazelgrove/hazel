function svg(tag, props, parent) {
  const el = document.createElementNS("http://www.w3.org/2000/svg", tag);
  for (const [key, value] of Object.entries(props)) el.setAttribute(key, value);
  parent.append(el);
  return el;
}

function paint(role) {
  if (role === "transparent" || role === "none") return role;
  if (!/^[a-z]+$/.test(role)) throw Error("Invalid palette role");
  return "var(--tree-" + role + ")";
}

function drawMark(parent, {c, v}) {
  const rotate = "rotate(" + (v.angle ?? 0) + ")";
  if (c === "Caption") {
    svg("text", {x:v.x, y:v.y, transform:rotate, "text-anchor":v.anchor, fill:paint(v.color),
      "font-size":v.size, "font-weight":v.weight}, parent).textContent = v.value;
    return;
  }
  const {fill,stroke,width,interactive} = v.pen;
  const style = {fill:paint(fill), stroke:paint(stroke), "stroke-width":width};
  if (interactive) style.class = "glyph";
  switch (c) {
    case "Circle": return svg("circle", {...style, r:v.radius}, parent);
    case "Rectangle": return svg("rect", {...style, x:v.x, y:v.y, width:v.width, height:v.height,
      rx:v.corner, transform:rotate}, parent);
    case "Ellipse": return svg("ellipse", {...style, rx:v.rx, ry:v.ry, transform:rotate}, parent);
    default: throw Error("Unknown SVG primitive");
  }
}

const pose = ({x,y,size,opacity = 1}) => ({x,y,size,opacity});

function anchors(tree, other, ask) {
  const lookup = id => other.has(id) ? {h:pose(other.get(id)), t:null} : null;
  const result = new Map();
  for (let p = ask("Align", {tree,lookup}); p; p = p.t) result.set(p.h.id, p.h.pose);
  return result;
}

function motion(canvas, ask) {
  let previous, frame;
  return next => {
    cancelAnimationFrame(frame);
    const before = previous;
    previous = next;
    const positions = new Map();
    const targets = new Map(next.items.map(item => [item.id, item]));
    next.positions = positions;
    const animate = before && !matchMedia("(prefers-reduced-motion: reduce)").matches;
    canvas.toggleAttribute("data-moving", !!animate);
    const motions = [], lines = [...next.lines];
    const from = animate ? anchors(next.tree, before.positions, ask) : targets;
    if (animate) {
      const to = anchors(before.tree, targets, ask);
      const retiring = svg("g", {"pointer-events":"none", "aria-hidden":true}, canvas);
      canvas.prepend(retiring);
      for (const item of before.items) {
        const id = item.id;
        if (targets.has(id)) continue;
        const g = item.g;
        g.removeAttribute("data-id");
        g.removeAttribute("role");
        g.removeAttribute("aria-pressed");
        retiring.append(g);
        motions.push({item, start:before.positions.get(id), end:to.get(id)});
      }
      for (const link of before.lines) {
        if (targets.has(link.a) && targets.has(link.b)) continue;
        retiring.prepend(link.stroke);
        lines.push({...link, hit:null});
      }
      next.retiring = retiring;
    }
    for (const item of next.items) {
      motions.push({item, start:from.get(item.id), end:item});
    }
    const tweens = motions.reduceRight((t,{start,end}) =>
      ({h:{start:pose(start), finish:pose(end)},t}), null);
    let startTime;
    function draw(now) {
      if (!canvas.isConnected) return;
      startTime ??= now;
      let {poses,again} = ask("Animate", {elapsed:now-startTime, animate:!!animate, tweens});
      for (const {item} of motions) {
        const {x,y,size,opacity} = poses.h;
        positions.set(item.id, poses.h);
        poses = poses.t;
        item.g.setAttribute("transform", `translate(${x},${y}) scale(${size/item.size})`);
        item.g.setAttribute("opacity", opacity);
      }
      for (const {a,b,stroke,hit} of lines) {
        const p = positions.get(a), q = positions.get(b);
        const {start,first,second,finish,width,opacity} = ask("Connect", {upper:p, lower:q});
        const d = `M${start.x},${start.y} C${first.x},${first.y} ${second.x},${second.y} ${finish.x},${finish.y}`;
        stroke.setAttribute("d", d);
        stroke.setAttribute("stroke-width", width);
        stroke.setAttribute("opacity", opacity);
        hit?.setAttribute("d", d);
      }
      if (next.ground) next.ground.setAttribute("transform", "translate(0," + positions.get(next.origin).y + ")");
      if (again) frame = requestAnimationFrame(draw);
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
    <svg></svg>
    <footer></footer>`;
  root.append(panel);
  const canvas = panel.querySelector("svg");
  // Delegate input once. Redrawing a large fan replaces hundreds of SVG elements.
  const pick = target => {
    const el = target?.closest?.("[data-id],[data-pick]");
    return el && canvas.contains(el) ? el.dataset.id ?? el.dataset.pick : undefined;
  };
  function activate(event) {
    const id = pick(event.target);
    if (!id) return;
    event.preventDefault();
    event.stopPropagation();
    panel.focus({preventScroll:true});
    select(id);
  }
  canvas.addEventListener("click", activate);
  canvas.addEventListener("keydown", e => { if (e.key === "Enter" || e.key === " ") activate(e); });
  canvas.addEventListener("pointerover", e => { if (e.pointerType !== "touch") preview(pick(e.target)); });
  canvas.addEventListener("pointerleave", () => preview());
  const transition = motion(canvas, ask);
  return view => {
    const {spec,sheet,heading,tree} = ask("Window", view);
    panel.querySelector("b").textContent = heading;
    panel.querySelector("header span").textContent = spec.caption;
    panel.querySelector("footer").textContent = spec.guide;
    preview();
    canvas.replaceChildren();
    panel.setAttribute("aria-label", spec.instructions);
    canvas.setAttribute("aria-label", spec.title);
    canvas.setAttribute("viewBox", [-spec.width/2, -spec.height/2, spec.width, spec.height].join(" "));
    const half = spec.width/2 - spec.inset;
    const ground = sheet.ground && svg("path", { d:"M"+(-half)+" 0h"+2*half, stroke:"var(--tree-line)", "stroke-dasharray":spec.dash+" "+spec.gap }, canvas);
    const lines = [], items = [];
    for (let p = sheet.wires; p; p = p.t) {
      const {a,b,target,stroke:role} = p.h;
      const color = paint(role);
      const stroke = svg("path", {fill:"none",stroke:color}, canvas);
      const hit = svg("path", { fill:"none", stroke:"transparent", "stroke-width":spec.hit_width, cursor:"pointer" }, canvas);
      lines.push({a,b,stroke,hit});
      hit.dataset.pick = target;
    }
    for (let p = sheet.icons; p; p = p.t) {
      const {glyph, selected, style} = p.h;
      const {title, marks} = style;
      const g = svg("g", { role:"button", tabindex:-1,
        "aria-label":title, "aria-pressed":selected, "data-id":glyph.id }, canvas);
      svg("title", {}, g).textContent = title;
      for (let p = marks; p; p = p.t) drawMark(g, p.h);
      items.push({id:glyph.id, x:glyph.x, y:glyph.y, size:glyph.size, g});
    }
    transition({items, lines, ground, tree, origin:sheet.ground});
  };
}

// Defer a single vertical arrow until keyup so either half of a chord
// can arrive first. A chord never also emits a straight step on release.
export function navigation(root, select, ask, current) {
  const host = root.host;
  const panel = host.parentElement;
  const area = root.querySelector("section");
  area.tabIndex = 0;
  const events = new AbortController();
  const options = { capture: true, signal: events.signal };
  let chord;
  const reset = () => { chord = undefined; };
  function handle(e) {
    if (!panel.contains(document.activeElement) || e.ctrlKey || e.altKey || e.metaKey || e.shiftKey) {
      reset();
      return;
    }
    if (!["ArrowUp","ArrowDown","ArrowLeft","ArrowRight"].includes(e.key)) return;
    e.preventDefault();
    e.stopImmediatePropagation();
    const motion = ask("ArrowKey", {chord:chord ?? ask("ReleaseKeys"), key:e.key,
      released:e.type === "keyup", repeated:e.repeat});
    chord = motion.chord;
    if (motion.side.c === "Neither") return;
    const cursor = current();
    if (cursor) select(ask("Navigate", {...cursor,motion}));
  }
  window.addEventListener("keydown", handle, options);
  window.addEventListener("keyup", handle, options);
  window.addEventListener("blur", reset, options);
  root.addEventListener("pointerdown", () => area.focus({preventScroll:true}), options);
  return () => events.abort();
}
