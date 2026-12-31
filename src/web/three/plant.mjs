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

// The host indexes entries in dependency order. Hazel supplies the
// direction of every link and the owner and layer of every buffer.
export function draw(scene, ask) {
  const layers = new Map([["Shared", batch()], ["Retained", batch()]]);
  const graph = new Map();
  function index({id, depth, kind, glyph, geometry, position, height, toward}) {
    requireData(typeof id === "string" && id && !graph.has(id));
    requireData(Number.isInteger(depth) && typeof kind === "string" && Number.isFinite(height));
    const item = {id, depth, kind, glyph, geometry, height, up:[], down:[], toward};
    for (const previous of list(toward, 1)) {
      item.towardBase = graph.get(previous);
      requireData(item.towardBase);
    }
    if (position.c === "At") {
      item.point = vector(position.v);
      const previous = item.towardBase?.points;
      if (previous) requireData(previous.at(-1).distanceTo(item.point) < 0.00001);
    } else {
      requireData(position.c === "Along");
      item.points = Array.from(list(position.v, 256), vector);
      requireData(item.points.length > 1);
      const previous = item.towardBase?.point;
      if (previous) requireData(item.points[0].distanceTo(previous) < 0.00001);
    }
    graph.set(id, item);
    return item;
  }
  const origin = index(scene.origin);
  let seed = scene.seed;
  for (const stroke of list(scene.strokes, 6000)) {
    const from = graph.get(stroke.parent);
    requireData(from?.point);
    const {x,y,z} = from.point;
    const mesh = ask("Tessellate", {stroke, origin:{x,y,z}, seed});
    seed = mesh.seed;
    for (const entry of list(mesh.entries, 256)) index(entry);
    for (const {lower,upper} of list(mesh.rises, 256)) {
      const low = graph.get(lower), high = graph.get(upper);
      requireData(low && high && low !== high);
      low.up.push(high);
      high.down.push(low);
    }
    for (const {owner,layer,buffer} of list(mesh.draws, 256)) {
      const item = graph.get(owner);
      requireData(item && layers.has(layer.c));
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
  const ids = items => items.reduceRight((t, item) => ({h:item.id, t}), null);
  const lookup = id => {
    const item = graph.get(id);
    requireData(item);
    const {kind, glyph, depth, geometry, height, up, down, toward} = item;
    return {id, kind, glyph, depth, geometry, height, up:ids(up), down:ids(down), toward};
  };
  return {graph, lookup, origin, connections:layers.get("Shared").finish(),
    caps:layers.get("Retained").finish(), camera, ring};
}
