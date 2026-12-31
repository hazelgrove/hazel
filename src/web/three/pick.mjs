import { Raycaster, Vector2 } from "three";

// The renderer owns projection and raycasting. The slide decides which
// object the distances identify, including when a ray misses the mesh.
export function pick(camera, meshes, graph, ask, tolerance, x, y, width, height) {
  const ray = new Raycaster();
  ray.setFromCamera(new Vector2(x * 2 / width - 1, 1 - y * 2 / height), camera);
  const [hit] = ray.intersectObjects(meshes, false);
  const screen = p => new Vector2((p.x + 1) * width / 2, (1 - p.y) * height / 2);
  const cursor = new Vector2(x, y);
  if (hit) {
    const id = hit.object.geometry.userData.targets[hit.faceIndex];
    const edge = graph.get(id);
    if (!edge?.points) return ask("Pick", {c:"SurfaceHit", v:id});
    const a = screen(edge.up[0].point.clone().project(camera));
    const b = screen(edge.down[0].point.clone().project(camera));
    return ask("Pick", {c:"BranchHit", v:{
      span:a.distanceTo(b), upper_distance:cursor.distanceTo(a), lower_distance:cursor.distanceTo(b),
      upper_id:edge.up[0].id, lower_id:edge.down[0].id, branch_id:id
    }});
  }
  const nodes = Array.from(graph.values()).filter(node => node.point);
  const sample = i => {
    const {id, point} = nodes[i];
    const p = point.clone().project(camera);
    return {id, distance:cursor.distanceTo(screen(p)), clip_z:p.z};
  };
  return ask("Pick", {c:"Background", v:{count:nodes.length, sample, tolerance}});
}

export function onPick(canvas, targetAt, choose, ask, hover) {
  let session, target;
  for (const [name, phase] of Object.entries({
    pointerdown:"Press", pointermove:"MovePointer", pointerup:"Release", pointercancel:"Cancel", pointerleave:"Leave"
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
      case "Dismiss": hover(null); break;
      case "Preview": hover(e); break;
    }
  });
}
