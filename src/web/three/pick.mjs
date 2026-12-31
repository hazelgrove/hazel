import { Matrix4, Raycaster, Vector2 } from "three";

export function rayAt(camera, {meshes}, x, y, width, height) {
  const ray = new Raycaster();
  ray.setFromCamera(new Vector2(x * 2 / width - 1, 1 - y * 2 / height), camera);
  const [hit] = ray.intersectObjects(meshes, false);
  // Three.js stores matrices by column. Send four rows in world-to-clip order.
  const m = new Matrix4().multiplyMatrices(camera.projectionMatrix, camera.matrixWorldInverse).elements;
  const row = i => ({x:m[i], y:m[i+4], z:m[i+8], w:m[i+12]});
  return {hit:hit?.object.geometry.userData.targets[hit.faceIndex] ?? "",
    cursor:{x,y}, width, height, matrix:{x:row(0), y:row(1), z:row(2), w:row(3)}};
}

export function modifiers(e) {
  return {ctrl:!!e.ctrlKey, shift:!!e.shiftKey, alt:!!e.altKey, meta:!!e.metaKey};
}

export function onPick(canvas, signal, targetAt, ask) {
  function forward(e) {
    const contact = {pointer:e.pointerId, x:e.clientX, y:e.clientY};
    // Intersect the mesh before entering the time-limited Hazel callback.
    const rays = e.type === "pointerdown" ? {h:targetAt(contact), t:null} : null;
    ask("Input", {c:"Gesture", v:{event:e.type, rays, contact, primary:e.isPrimary,
      button:e.button, buttons:e.buttons, device:e.pointerType, modifiers:modifiers(e)}});
  }
  for (const name of ["pointerdown", "pointermove", "pointerup", "pointercancel", "pointerleave"])
    canvas.addEventListener(name, forward, {signal});
}
