import { Raycaster, Vector2 } from "three";

// Project lazily. A direct hit needs at most two endpoints.
export function rayAt(camera, {meshes,graph,nodes,lookup}, x, y, width, height) {
  const ray = new Raycaster();
  ray.setFromCamera(new Vector2(x * 2 / width - 1, 1 - y * 2 / height), camera);
  const [hit] = ray.intersectObjects(meshes, false);
  const project = ({id,point}) => {
    const {x,y,z} = point.clone().project(camera);
    return {id,x,y,z};
  };
  return {hit:hit?.object.geometry.userData.targets[hit.faceIndex] ?? "",
    cursor:{x,y}, width, height, lookup, project:id => project(graph.get(id)),
    count:nodes.length, sample:i => project(nodes[i])};
}

export function onPick(canvas, signal, targetAt, choose, ask, ready, hover) {
  let session;
  for (const [name, phase] of Object.entries({
    pointerdown:"Press", pointermove:"MovePointer", pointerup:"Release", pointercancel:"Cancel", pointerleave:"Leave"
  })) canvas.addEventListener(name, e => {
    if (!ready()) return;
    // Intersect the mesh before entering the time-limited Hazel callback.
    const input = phase === "Press" ? {c:phase, v:targetAt(e)} : {c:phase};
    const reply = ask("Gesture", {phase:input, previous:session ?? ask("NewPointer"),
      contact:{pointer:e.pointerId, x:e.clientX, y:e.clientY}, primary:e.isPrimary,
      button:e.button, buttons:e.buttons, touch:e.pointerType === "touch",
      modified:e.ctrlKey || e.shiftKey || e.metaKey || e.altKey});
    session = reply.session;
    if (reply.hover.c !== "Preserve") hover(reply.hover.c === "Preview" ? e : null);
    if (reply.choice) choose(reply.choice);
  }, {signal});
}
