import {BufferGeometry, Float32BufferAttribute} from "three";

function requireData(ok) {
  if (!ok) throw new Error("Invalid scene data");
}

export function* list(xs, limit) {
  for (let p = xs; p !== null; p = p.t) {
    requireData(p && --limit >= 0);
    yield p.h;
  }
}

const coordinate = n => Number.isFinite(n) && Math.abs(n) <= 10000;
function point(p) {
  requireData(coordinate(p.x) && coordinate(p.y) && coordinate(p.z));
  return p;
}

// Hazel supplies final indices. Each part may reference only its own vertices.
function upload(draws, lit) {
  const limit = lit ? 300000 : 512;
  const channel = n => Number.isFinite(n) && Math.abs(n) <= 100;
  const positions = [], colors = [], indices = [], targets = [];
  for (const {vertices, faces} of draws) {
    const base = positions.length / 3;
    for (const {point:p, red, green, blue} of list(vertices, Math.min(65536, limit - base))) {
      requireData(channel(red) && channel(green) && channel(blue));
      const {x,y,z} = point(p);
      positions.push(x,y,z);
      if (lit) colors.push(red, green, blue);
    }
    const end = positions.length / 3;
    requireData(faces);
    const valid = i => Number.isInteger(i) && i >= base && i < end;
    for (const {owner,a,b,c_index} of list(faces, (end - base) * 2)) {
      requireData(valid(a) && valid(b) && valid(c_index));
      requireData(!lit || typeof owner === "string" && owner);
      indices.push(a,b,c_index);
      if (lit) targets.push(owner);
    }
  }
  const mesh = new BufferGeometry();
  mesh.setAttribute("position", new Float32BufferAttribute(positions, 3));
  mesh.setIndex(indices);
  if (lit) {
    mesh.setAttribute("color", new Float32BufferAttribute(colors, 3));
    mesh.userData.targets = targets;
    mesh.computeVertexNormals();
  }
  return mesh;
}

// Overlay buffers have no per-vertex material or picking data.
export function overlayGeometry({center, scale, buffer}) {
  requireData(Number.isFinite(scale) && scale > 0 && scale <= 10000);
  return {position:point(center), scale, geometry:upload([buffer], false)};
}

function* chunks(work, ask) {
  for (let remaining = 6000; remaining > 0; --remaining) {
    const {draws, next} = ask("Tessellate", work);
    yield* list(draws, 256);
    if (next === null) return;
    requireData(next?.t === null);
    work = next.h;
  }
  throw new Error("Scene exceeds the upload limit");
}

export function draw(scene, ask) {
  const ring = Array.from(list(scene.ring, 2048), point);
  requireData(ring.length >= 3);
  return {body:upload(chunks(scene.work, ask), true), ring};
}
