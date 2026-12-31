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

// Keep the last painted pose on each live symbol. A second click can
// interrupt the frame loop before the first transition has finished.
function motion(canvas, ask) {
  let previous, frame;
  const layout = view => ({
    tree:view?.tree ?? null,
    find:id => view?.items.has(id) ? {h:view.items.get(id).pose, t:null} : null
  });
  function paintFrame(view, drawings) {
    for (let p = drawings; p; p = p.t) {
      const {id, pose, symbol, wire} = p.h;
      if (symbol) {
        const item = view.items.get(id);
        item.pose = pose;
        item.g.setAttribute("transform", `translate(${pose.x},${pose.y}) scale(${pose.size/item.size})`);
        item.g.setAttribute("opacity", pose.opacity);
      }
      if (wire) {
        const {stroke,hit} = view.lines.get(id);
        const {start,first,second,finish,width,opacity} = wire.h;
        const d = `M${start.x},${start.y} C${first.x},${first.y} ${second.x},${second.y} ${finish.x},${finish.y}`;
        stroke.setAttribute("d", d);
        stroke.setAttribute("stroke-width", width);
        stroke.setAttribute("opacity", opacity);
        hit.setAttribute("d", d);
      }
    }
  }
  return next => {
    cancelAnimationFrame(frame);
    const before = previous;
    previous = next;
    const timeline = ask("Align", {before:layout(before), after:layout(next),
      reduced:matchMedia("(prefers-reduced-motion: reduce)").matches});
    const retiring = timeline.leave && svg("g", {"pointer-events":"none","aria-hidden":true}, canvas);
    if (retiring) canvas.prepend(retiring);
    for (let p = timeline.leave; p; p = p.t) {
      const {id, symbol, wire} = p.h;
      if (symbol) {
        const {g} = before.items.get(id);
        for (const attr of ["data-id","role","aria-pressed","tabindex"]) g.removeAttribute(attr);
        retiring.append(g);
      }
      if (wire) retiring.prepend(before.lines.get(id).stroke);
    }
    canvas.toggleAttribute("data-moving", timeline.animate);
    const start = performance.now();
    function draw(now) {
      if (!canvas.isConnected) return;
      const sample = ask("Animate", {elapsed:now-start, timeline});
      paintFrame(next, sample.enter);
      paintFrame(before, sample.leave);
      if (next.ground) next.ground.setAttribute("transform", "translate(0," + next.items.get(next.origin).pose.y + ")");
      if (sample.again) frame = requestAnimationFrame(draw);
      else {
        canvas.removeAttribute("data-moving");
        retiring?.remove();
      }
    }
    draw(start);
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
  return ({spec,sheet,heading,tree}) => {
    panel.querySelector("b").textContent = heading;
    panel.querySelector("header span").textContent = spec.caption;
    panel.querySelector("footer").textContent = spec.guide;
    preview();
    canvas.replaceChildren();
    panel.setAttribute("aria-label", spec.instructions);
    canvas.setAttribute("aria-label", spec.title);
    const {x,y,width,height} = spec.bounds;
    canvas.setAttribute("viewBox", [x,y,width,height].join(" "));
    const {left,right,color,dash,gap} = spec.line;
    const ground = sheet.ground && svg("line", {x1:left, x2:right, y1:0, y2:0,
      stroke:paint(color), "stroke-dasharray":dash+" "+gap}, canvas);
    const lines = new Map(), items = new Map();
    for (let p = sheet.wires; p; p = p.t) {
      const {child,target,stroke:role,hit_color,hit_width} = p.h;
      const color = paint(role);
      const stroke = svg("path", {fill:"none",stroke:color}, canvas);
      const hit = svg("path", { fill:"none", stroke:paint(hit_color), "stroke-width":hit_width, cursor:"pointer" }, canvas);
      lines.set(child, {stroke,hit});
      hit.dataset.pick = target;
    }
    for (let p = sheet.icons; p; p = p.t) {
      const {id, pose, selected, style} = p.h;
      const {title, marks} = style;
      const g = svg("g", { role:"button", tabindex:-1,
        "aria-label":title, "aria-pressed":selected, "data-id":id }, canvas);
      svg("title", {}, g).textContent = title;
      for (let p = marks; p; p = p.t) drawMark(g, p.h);
      items.set(id, {size:pose.size, pose, g});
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
    if (!panel.contains(document.activeElement)) {
      reset();
      return;
    }
    const cursor = current();
    if (!cursor) return;
    const motion = ask("ArrowKey", {...cursor, key:{chord:chord ?? ask("ReleaseKeys"), key:e.key,
      released:e.type === "keyup", repeated:e.repeat,
      modified:e.ctrlKey || e.altKey || e.metaKey || e.shiftKey}});
    chord = motion.chord;
    if (!motion.handled) return;
    e.preventDefault();
    e.stopImmediatePropagation();
    select(motion.choice);
  }
  window.addEventListener("keydown", handle, options);
  window.addEventListener("keyup", handle, options);
  window.addEventListener("blur", reset, options);
  root.addEventListener("pointerdown", () => area.focus({preventScroll:true}), options);
  return () => events.abort();
}
