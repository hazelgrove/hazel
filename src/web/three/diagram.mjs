function paint(role) {
  if (role === "transparent" || role === "none") return role;
  if (!/^[a-z]+$/.test(role)) throw Error("Invalid palette role");
  return "var(--tree-" + role + ")";
}

// Only these SVG primitives cross the boundary. Text is always literal.
const tags = new Map(Object.entries({
  Group:"g", Title:"title", Text:"text", Circle:"circle", Rect:"rect", Ellipse:"ellipse", Line:"line", Path:"path"
}));
const attributes = new Map(Object.entries({
  X:"x", Y:"y", Radius:"r", Rx:"rx", Ry:"ry", Width:"width", Height:"height", Rotate:"transform",
  Fill:"fill", Stroke:"stroke", StrokeWidth:"stroke-width", Dash:"stroke-dasharray", Anchor:"text-anchor",
  FontSize:"font-size", Weight:"font-weight", Left:"x1", Right:"x2", ClassName:"class", Role:"role",
  TabIndex:"tabindex", Label:"aria-label", Pressed:"aria-pressed", Identity:"data-id", Pick:"data-pick"
}));
function draw(parent, {c,v}) {
  if (c === "Words") return parent.append(document.createTextNode(v));
  const tag = tags.get(v.tag.c);
  if (!tag) throw Error("Unknown SVG primitive");
  const el = document.createElementNS("http://www.w3.org/2000/svg", tag);
  for (let p = v.attrs; p; p = p.t) {
    const {c,v} = p.h, key = attributes.get(c);
    if (!key) throw Error("Unknown SVG attribute");
    el.setAttribute(key, c === "Fill" || c === "Stroke" ? paint(v) : c === "Rotate" ? `rotate(${v})` : v);
  }
  for (let p = v.children; p; p = p.t) draw(el, p.h);
  parent.append(el);
  return el;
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
    const retiring = timeline.leave && document.createElementNS(canvas.namespaceURI, "g");
    if (retiring) {
      retiring.setAttribute("aria-hidden", "true");
      retiring.setAttribute("pointer-events", "none");
      canvas.prepend(retiring);
    }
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
    g[role], [data-pick] {cursor:pointer;outline:none} g[role]:is(:hover,:focus-visible) .glyph {stroke:var(--tree-purple);stroke-width:3}
    </style><header><b></b><span></span></header>
    <svg></svg>
    <footer></footer>`;
  root.append(panel);
  const canvas = panel.querySelector("svg");
  // Delegate input once. Redrawing a large fan replaces hundreds of SVG elements.
  function interact(e) {
    if (!canvas.firstChild) return; // No live drawing on an incompatible slide.
    const el = e.target?.closest?.("[data-id],[data-pick]");
    const id = el && canvas.contains(el) ? el.dataset.id ?? el.dataset.pick : "";
    const action = ask("DiagramInput", {event:e.type, key:e.key ?? "", touch:e.pointerType === "touch", id});
    if (action.c === "Peek") preview(action.v || undefined);
    if (action.c === "Activate") {
      e.preventDefault();
      e.stopPropagation();
      panel.focus({preventScroll:true});
      select(action.v);
    }
  }
  for (const type of ["click", "keydown", "pointerover", "pointerleave"])
    canvas.addEventListener(type, interact);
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
    const ground = sheet.ground && draw(canvas, spec.line);
    const lines = new Map(), items = new Map();
    for (let p = sheet.wires; p; p = p.t) {
      const {child,stroke,hit} = p.h;
      lines.set(child, {stroke:draw(canvas, stroke), hit:draw(canvas, hit)});
    }
    for (let p = sheet.icons; p; p = p.t) {
      const {id, pose, drawing} = p.h;
      items.set(id, {size:pose.size, pose, g:draw(canvas, drawing)});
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
