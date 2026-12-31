import {BufferGeometry, Float32BufferAttribute, Vector3} from "three";

function requireData(ok) {
  if (!ok) throw new Error("Invalid scene data");
}

// Three.js subdivides these primitives outside the slide's execution budget.
// Limit each axis to 64 subdivisions (at most 65 x 65 vertices per marker).
export function validMarker({c,v}) {
  if (c === "Surface") return true;
  const axis = (n,min) => Number.isInteger(n) && n >= min && n <= 64;
  if (!Number.isFinite(v?.radius) || v.radius <= 0 || v.radius > 10000) return false;
  return c === "Tube" ? axis(v.segments,1) && axis(v.sides,3)
    : c === "Ball" && axis(v.slices,3) && axis(v.stacks,2);
}

function* list(xs, limit) {
  for (let p = xs; p !== null; p = p.t) {
    requireData(p && --limit >= 0);
    yield p.h;
  }
}

function vector({x, y, z}) {
  requireData([x,y,z].every(n => Number.isFinite(n) && Math.abs(n) <= 10000));
  return new Vector3(x,y,z);
}

// Batch indexed triangle buffers, preserving per-face picking identities.
function batch() {
  const channel = n => Number.isFinite(n) && Math.abs(n) <= 100;
  const positions = [], colors = [], indices = [], targets = [];
  return {
    add(id, {vertices, faces}) {
      const start = indices.length;
      const base = positions.length / 3;
      for (const {point, red, green, blue} of list(vertices, 65536)) {
        requireData(positions.length < 900000 && channel(red) && channel(green) && channel(blue));
        vector(point).toArray(positions, positions.length);
        colors.push(red, green, blue);
      }
      const size = positions.length / 3 - base;
      const valid = i => Number.isInteger(i) && i >= 0 && i < size;
      for (const {a,b,c_index} of list(faces, size * 2)) {
        requireData(valid(a) && valid(b) && valid(c_index));
        indices.push(base+a, base+b, base+c_index);
        targets.push(id);
      }
      requireData(indices.length > start);
      return {start, count:indices.length-start};
    },
    finish() {
      const mesh = new BufferGeometry();
      mesh.setAttribute("position", new Float32BufferAttribute(positions, 3));
      mesh.setAttribute("color", new Float32BufferAttribute(colors, 3));
      mesh.setIndex(indices);
      mesh.userData.targets = targets;
      mesh.computeVertexNormals();
      return mesh;
    }
  };
}

// Keep Hazel's immutable values encoded. Only the builder gets a writer.
function index(limit) {
  const table = new Map();
  const read = key => {
    requireData(table.has(key));
    return table.get(key);
  };
  const add = (key, value) => {
    requireData(typeof key === "string" && key && table.size < limit && !table.has(key));
    table.set(key, value);
  };
  const view = Object.freeze({
    get:key => table.get(key), has:key => table.has(key), values:() => table.values(),
    get size() { return table.size; }
  });
  return {read, add, view};
}

// Forward references are legal. Validate them once, after the last upload.
function validateLinks(entries) {
  for (const entry of entries.view.values()) {
    const seen = new Set();
    function check(ids, reverse) {
      for (const id of list(ids, 256)) {
        requireData(id !== entry.id && !seen.has(id));
        seen.add(id);
        const other = entries.read(id);
        let found = false;
        for (const back of list(other[reverse], 256)) {
          if (back === entry.id) { found = true; break; }
        }
        requireData(found);
      }
    }
    check(entry.up, "down");
    check(entry.down, "up");
    if (entry.toward) requireData(seen.has(entry.toward.h));
  }
}

export function draw(scene, ask) {
  const layers = new Map([["Shared", batch()], ["Retained", batch()]]);
  const entries = index(12001), objects = index(12001);
  function upload(entry) {
    const {id, depth, kind, height, position, toward} = entry;
    requireData(Number.isInteger(depth) && typeof kind === "string" && Number.isFinite(height));
    let previous;
    for (const key of list(toward, 1)) previous = objects.read(key);
    const item = {id};
    if (position.c === "At") {
      item.point = vector(position.v);
      if (previous?.points) requireData(previous.points.at(-1).distanceTo(item.point) < 0.00001);
    } else {
      requireData(position.c === "Along");
      item.points = Array.from(list(position.v, 256), vector);
      requireData(item.points.length > 1);
      if (previous?.point) requireData(item.points[0].distanceTo(previous.point) < 0.00001);
    }
    entries.add(id, entry);
    objects.add(id, item);
    return item;
  }
  const origin = upload(scene.origin);
  let seed = scene.seed;
  for (const stroke of list(scene.strokes, 6000)) {
    const from = entries.read(stroke.parent).position;
    requireData(from.c === "At");
    const mesh = ask("Tessellate", {stroke, origin:from.v, seed});
    seed = mesh.seed;
    for (const entry of list(mesh.entries, 256)) upload(entry);
    for (const {owner,layer,buffer} of list(mesh.draws, 256)) {
      const item = objects.read(owner);
      requireData(layers.has(layer.c));
      const range = layers.get(layer.c).add(owner, buffer);
      if (layer.c === "Retained") {
        requireData(!item.surface);
        item.surface = range;
      }
    }
  }
  const {camera:{x,y,z,target}} = scene;
  const ring = Array.from(list(scene.ring, 2048), vector);
  const camera = [x,y,z,target];
  requireData(camera.every(Number.isFinite) && ring.length >= 3);
  validateLinks(entries);
  return {graph:objects.view, lookup:entries.read, origin,
    connections:layers.get("Shared").finish(),
    caps:layers.get("Retained").finish(), camera, ring};
}
