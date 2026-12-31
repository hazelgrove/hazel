import { Matrix4, Raycaster, Vector2 } from "three";

export function rayAt(camera, mesh, x, y, width, height) {
  const ray = new Raycaster();
  ray.setFromCamera(new Vector2(x * 2 / width - 1, 1 - y * 2 / height), camera);
  const [hit] = ray.intersectObject(mesh, false);
  // Three.js stores matrices by column. Send four rows in world-to-clip order.
  const m = new Matrix4().multiplyMatrices(camera.projectionMatrix, camera.matrixWorldInverse).elements;
  const row = i => ({x:m[i], y:m[i+4], z:m[i+8], w:m[i+12]});
  return {hit:hit?.object.geometry.userData.targets[hit.faceIndex] ?? "",
    cursor:{x,y}, width, height, matrix:{x:row(0), y:row(1), z:row(2), w:row(3)}};
}

// Only these target/event pairs are available. The slide supplies an optional
// message per event. No key outside the focused panel reaches the callback.
export function subscribe(root, routes, targetAt, ask, signal) {
  const panel = root.parentElement;
  const area = root.querySelector("section");
  const svg = area.querySelector("svg");
  const canvas = root.querySelector("canvas");
  function listen(node, slots, names, capture = false) {
    for (const name of names) {
      if (slots[name].c !== "Listen") continue;
      const kind = slots[name].v;
      node.addEventListener(name, e => {
        if (node === window && capture && !panel.contains(document.activeElement)) return;
        const modifiers = {ctrl:!!e.ctrlKey, shift:!!e.shiftKey, alt:!!e.altKey, meta:!!e.metaKey};
        if (node === canvas) {
          const contact = {pointer:e.pointerId, x:e.clientX, y:e.clientY};
          // Intersect before entering the time-limited Hazel callback.
          const rays = name === "pointerdown" ? {h:targetAt(contact), t:null} : null;
          ask("Input", {c:"Gesture", v:{kind, rays, contact, primary:e.isPrimary,
            button:e.button, buttons:e.buttons, device:e.pointerType, modifiers}});
          return;
        }
        const el = node === svg && e.target.closest?.("[data-id],[data-pick]");
        const tag = el && svg.contains(el) ? el.dataset : {};
        const reply = ask("Input", {c:"Navigate", v:{kind, modifiers,
          id:tag.id ?? tag.pick ?? "", key:e.key ?? "", repeated:!!e.repeat,
          device:e.pointerType ?? "", inside:node === panel && panel.contains(e.relatedTarget)}});
        if (reply.focus) area.focus({preventScroll:true});
        if (!reply.cancel) return;
        e.preventDefault();
        if (reply.immediate) e.stopImmediatePropagation();
        else e.stopPropagation();
      }, {signal, capture});
    }
  }
  listen(canvas, routes.canvas, ["pointerdown","pointermove","pointerup","pointercancel","pointerleave"]);
  listen(svg, routes.diagram, ["click","keydown","pointerover","pointerleave"]);
  listen(window, routes.panel, ["keydown","keyup"], true);
  listen(window, routes.panel, ["blur"]);
  listen(panel, routes.panel, ["focusout"]);
  listen(root, routes.panel, ["pointerdown"], true);
}
