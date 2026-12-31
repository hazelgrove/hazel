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
function motion(canvas, ask, signal) {
  let previous, frame;
  const layout = view => ({
    tree:view?.tree ?? null, origin:view?.origin ?? "",
    radius:id => view.items.get(id).size,
    find:id => view?.items.has(id) ? {h:view.items.get(id).pose, t:null} : null
  });
  function paintFrame(view, drawings) {
    for (let p = drawings; p; p = p.t) {
      const {id, pose, symbol, updates} = p.h;
      const item = view.items.get(id), line = view.lines.get(id);
      if (symbol) item.pose = pose;
      for (let u = updates; u; u = u.t) {
        const {target, change:{c,v}} = u.h;
        let key, value;
        switch (c) {
          case "Place":
            key = "transform";
            value = `translate(${v.x},${v.y}) scale(${v.scale})`;
            break;
          case "PathData":
            key = "d";
            value = `M${v.start.x},${v.start.y} C${v.first.x},${v.first.y} ${v.second.x},${v.second.y} ${v.finish.x},${v.finish.y}`;
            break;
          case "Fade": key = "opacity"; value = v; break;
          case "Thickness": key = "stroke-width"; value = v; break;
          default: throw Error("Unknown SVG adjustment");
        }
        switch (target.c) {
          case "IconGroup": item.g.setAttribute(key, value); break;
          case "GroundLine": view.ground.setAttribute(key, value); break;
          case "VisibleStroke": line.stroke.setAttribute(key, value); break;
          case "BothPaths":
            line.stroke.setAttribute(key, value);
            line.hit.setAttribute(key, value);
            break;
          default: throw Error("Unknown SVG target");
        }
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
      const {id, symbol, parent} = p.h;
      if (symbol) {
        const {g} = before.items.get(id);
        for (const attr of ["data-id","role","aria-pressed","tabindex"]) g.removeAttribute(attr);
        retiring.append(g);
      }
      if (parent) retiring.prepend(before.lines.get(id).stroke);
    }
    canvas.toggleAttribute("data-moving", timeline.animate);
    const start = performance.now();
    function draw(now) {
      if (!canvas.isConnected || signal.aborted) return;
      const sample = ask("Animate", {elapsed:now-start, timeline});
      paintFrame(next, sample.enter);
      paintFrame(before, sample.leave);
      if (sample.again) frame = requestAnimationFrame(draw);
      else {
        canvas.removeAttribute("data-moving");
        retiring?.remove();
      }
    }
    draw(start);
  };
}

export function diagram(root, select, preview, ask, signal) {
  const panel = root.querySelector("section");
  const canvas = panel.querySelector("svg");
  // Delegate input once. Redrawing a large fan replaces hundreds of SVG elements.
  function target(e) {
    const el = e.target?.closest?.("[data-id],[data-pick]");
    return el && canvas.contains(el) ? el.dataset.id ?? el.dataset.pick : "";
  }
  function listen(name, encode) {
    canvas.addEventListener(name, e => {
      if (!canvas.firstChild) return; // No live drawing on an incompatible slide.
      const action = ask("DiagramInput", encode(e));
      if (action.c === "Peek") preview(action.v || undefined);
      if (action.c === "Activate") {
        e.preventDefault();
        e.stopPropagation();
        panel.focus({preventScroll:true});
        select(action.v);
      }
    }, {signal});
  }
  listen("click", e => ({c:"Click", v:target(e)}));
  listen("keydown", e => ({c:"KeyDown", v:{id:target(e), key:e.key}}));
  listen("pointerover", e => ({c:"PointerOver", v:{id:target(e), touch:e.pointerType === "touch"}}));
  listen("pointerleave", () => ({c:"PointerLeave"}));
  const transition = motion(canvas, ask, signal);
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
  const panel = root.parentElement;
  const area = root.querySelector("section");
  area.tabIndex = 0;
  const events = new AbortController();
  const options = { capture: true, signal: events.signal };
  let chord, focusOnPress = false;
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
  root.addEventListener("pointerdown", () => {
    if (focusOnPress) area.focus({preventScroll:true});
  }, options);
  return {
    configure(enabled) { focusOnPress = enabled; },
    dispose() { events.abort(); }
  };
}
