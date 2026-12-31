import { Raycaster, Vector2 } from "three";

// Prefer the front surface. Endpoints have a small screen-space target,
// leaving a selectable middle even on short branches.
export function pick(camera, meshes, graph, ask, x, y, width, height) {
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
    const part = ask("Pick", {span:a.distanceTo(b), upper:cursor.distanceTo(a), lower:cursor.distanceTo(b)});
    if (part === 1) return edge.up[0].id;
    if (part === 2) return edge.down[0].id;
    return id;
  }
  // A root tip can be thinner than one pixel. Allow a near miss on a
  // node, but never select through an intervening surface.
  let nearest, distance = 5;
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

export function onPick(canvas, targetAt, choose) {
  let press, target;
  canvas.addEventListener("pointerdown", e => {
    press = e.isPrimary && e.button === 0 && !e.ctrlKey && !e.shiftKey && !e.metaKey ? e : null;
    // Orbit may move the tree under the pointer before release.
    if (press) {
      const rect = canvas.getBoundingClientRect();
      target = targetAt(e.clientX - rect.left, e.clientY - rect.top, rect.width, rect.height);
    }
  });
  const moved = e => !press || e.pointerId !== press.pointerId ||
    Math.hypot(e.clientX - press.clientX, e.clientY - press.clientY) > 4;
  canvas.addEventListener("pointermove", e => { if (moved(e)) press = null; });
  canvas.addEventListener("pointercancel", () => { press = null; });
  canvas.addEventListener("pointerup", e => {
    if (!moved(e)) choose(target);
    press = null;
  });
}
