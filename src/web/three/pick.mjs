import { Raycaster, Vector2 } from "three";

// Prefer the front surface. Endpoints have a small screen-space target,
// leaving a selectable middle even on short branches.
export function pick(camera, meshes, graph, ask, tolerance, x, y, width, height) {
  const ray = new Raycaster();
  ray.setFromCamera(new Vector2(x * 2 / width - 1, 1 - y * 2 / height), camera);
  const [hit] = ray.intersectObjects(meshes, false);
  const project = point => {
    const p = point.clone().project(camera);
    return new Vector2((p.x + 1) * width / 2, (1 - p.y) * height / 2);
  };
  const cursor = new Vector2(x, y);
  if (hit) {
    const id = hit.object.geometry.userData.targets[hit.faceIndex];
    const edge = graph.get(id);
    if (!edge?.points) return id;
    const a = project(edge.up[0].point), b = project(edge.down[0].point);
    return ask("Pick", {span:a.distanceTo(b), upper_distance:cursor.distanceTo(a), lower_distance:cursor.distanceTo(b),
      upper_id:edge.up[0].id, lower_id:edge.down[0].id, branch_id:id});
  }
  // A root tip can be thinner than one pixel. Allow a near miss on a
  // node, but never select through an intervening surface.
  let nearest, distance = tolerance;
  for (const node of graph.values()) {
    if (!node.point) continue;
    const p = node.point.clone().project(camera);
    if (Math.abs(p.z) > 1) continue;
    const d = cursor.distanceTo(project(node.point));
    if (d < distance) {
      distance = d;
      nearest = node.id;
    }
  }
  return nearest;
}

export function onPick(canvas, targetAt, choose, ask, hover) {
  let session, target;
  for (const [name, phase] of Object.entries({
    pointerdown:"Press", pointermove:"MovePointer", pointerup:"Release", pointercancel:"Cancel"
  })) canvas.addEventListener(name, e => {
    const reply = ask("Gesture", {phase:{c:phase}, previous:session ?? ask("NewPointer"),
      contact:{pointer:e.pointerId, x:e.clientX, y:e.clientY}, primary:e.isPrimary,
      button:e.button, buttons:e.buttons, touch:e.pointerType === "touch",
      modified:e.ctrlKey || e.shiftKey || e.metaKey || e.altKey});
    session = reply.session;
    switch (reply.command.c) {
      case "Capture": hover(null); target = targetAt(e); break;
      case "Confirm": choose(target); target = undefined; break;
      case "Clear": hover(null); target = undefined; break;
      case "Preview": hover(e); break;
    }
  });
  canvas.addEventListener("pointerleave", () => hover(null));
}
