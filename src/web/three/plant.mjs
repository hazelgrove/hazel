import {BufferGeometry, Color, Float32BufferAttribute, Vector3} from "three";

function requireData(ok) {
  if (!ok) throw new Error("Invalid scene data");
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
  const positions = [], colors = [], indices = [], targets = [];
  return {
    add(id, {paint, vertices, faces}) {
      const color = new Color();
      if (paint.c === "RGB") color.setHex(paint.v);
      else {
        requireData(paint.c === "HSL");
        color.setHSL(paint.v.hue, paint.v.saturation, paint.v.lightness);
      }
      const start = indices.length;
      const base = positions.length / 3;
      for (const {point, shade} of list(vertices, 65536)) {
        requireData(positions.length < 900000 && Number.isFinite(shade) && Math.abs(shade) <= 100);
        vector(point).toArray(positions, positions.length);
        colors.push(color.r*shade, color.g*shade, color.b*shade);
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

// The program supplies graph identities, depth, attachment, centerlines,
// material and vertices. The binding indexes those data for Three.js.
export function draw(scene, ask) {
  const connections = batch(), caps = batch();
  const graph = new Map();
  function add(object) {
    requireData(typeof object.id === "string" && object.id && !graph.has(object.id));
    graph.set(object.id, object);
    return object;
  }
  function node({id, depth, kind, glyph}, point) {
    requireData(Number.isInteger(depth) && typeof kind === "string");
    return add({id, depth, kind, glyph, point, up:[], down:[]});
  }
  const origin = node(scene.origin, new Vector3());
  let seed = scene.seed;
  for (const stroke of list(scene.strokes, 6000)) {
    const from = graph.get(stroke.parent);
    requireData(from?.point);
    const {x,y,z} = from.point;
    const mesh = ask("Tessellate", {stroke, origin:{x,y,z}, seed});
    seed = mesh.seed;
    const points = Array.from(list(mesh.points, 256), vector);
    requireData(points.length > 1 && points[0].distanceTo(from.point) < 0.00001);
    const to = node(stroke.node, points.at(-1));
    const {kind,glyph,upper,lower} = mesh.link;
    const low = graph.get(lower), high = graph.get(upper);
    requireData((low === from && high === to) || (low === to && high === from));
    const edge = add({id:stroke.edge, kind, glyph, points, up:[high], down:[low], towardBase:from});
    low.up.push(edge);
    high.down.push(edge);
    to.towardBase = edge;
    connections.add(edge.id, mesh.surface);
    for (const cap of list(mesh.cap, 1)) to.surface = caps.add(to.id, cap);
  }
  const {camera:{x,y,z,target}} = scene;
  const ring = Array.from(list(scene.ring, 2048), vector);
  const camera = [x,y,z,target];
  requireData(camera.every(Number.isFinite) && ring.length >= 3);
  const ids = items => items.reduceRight((t, item) => ({h:item.id, t}), null);
  const lookup = id => {
    const item = graph.get(id);
    requireData(item);
    const geometry = {c:item.surface ? "LeafMesh" : item.points ? "BranchLine" : "NodePoint"};
    return {id, kind:item.kind, glyph:item.glyph, depth:item.depth ?? 0, geometry,
      height:(item.point ?? item.down[0].point).y, up:ids(item.up), down:ids(item.down),
      toward:item.towardBase ? {h:item.towardBase.id, t:null} : null};
  };
  return {graph, lookup, origin, connections:connections.finish(), caps:caps.finish(), camera, ring};
}
