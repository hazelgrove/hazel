import { BufferGeometry, Color, Float32BufferAttribute, Vector3 } from "three";

const Y = new Vector3(0, 1, 0);
const radial = (a, y) => new Vector3(Math.cos(a), y, Math.sin(a));

// Batch the stem, woody forks and rootlets together; a mesh per twig would
// require thousands of draw calls even when the camera is far away.
function surface() {
  const positions = [], colors = [], indices = [], targets = [];
  return {
    // A range in the batched mesh can be highlighted independently.
    get indexCount() { return indices.length; },
    vertex(p, color) {
      positions.push(p.x, p.y, p.z);
      colors.push(color.r, color.g, color.b);
      return positions.length / 3 - 1;
    },
    quad(a, b, c, d, id) {
      targets.push(id, id);
      indices.push(a, b, c, a, c, d);
    },
    finish(stem = []) {
      const mesh = new BufferGeometry();
      mesh.setAttribute("position", new Float32BufferAttribute(positions, 3));
      mesh.setAttribute("color", new Float32BufferAttribute(colors, 3));
      // Raycaster reports triangle indices even for indexed geometry.
      // Stem segments acquire their branch IDs after all joints are known.
      mesh.userData.targets = targets.map(t => typeof t === "number" ? stem[t] : t);
      mesh.setIndex(indices);
      mesh.computeVertexNormals();
      return mesh;
    }
  };
}

export function draw(source) {
  if (source.length > 500000) throw new Error("Scene too large");
  // Repeatable branching keeps the specimen stable across edits and reloads.
  let seed = 137;
  const random = () => (seed = seed * 16807 % 2147483647) / 2147483647;
  const wood = surface(), foliage = surface();
  let leaves = 0, tips = 0;

  // Carry a ring frame along the branch so ridges run lengthwise.
  function limb(points, r0, r1, rgb, id) {
    const sides = r0 > 0.09 ? 18 : r0 > 0.024 ? 9 : 5;
    const bark = new Color(rgb).multiplyScalar(0.76 + random() * 0.42);
    const ridges = Array.from({length: sides}, () => random());
    let axis = new Vector3(1, 0, 0);
    for (let i = 0; i < points.length; i++) {
      const t = i / (points.length - 1);
      const tangent = points[Math.min(i + 1, points.length - 1)].clone()
        .sub(points[Math.max(i - 1, 0)]).normalize();
      if (Math.abs(axis.dot(tangent)) > 0.99) axis = Y.clone();
      const across = tangent.clone().cross(axis).normalize();
      axis.crossVectors(across, tangent).normalize();
      const radius = r1 + (r0 - r1) * (1 - t) ** 1.5;
      for (let j = 0; j < sides; j++) {
        const angle = j * 2 * Math.PI / sides;
        const r = radius * (0.91 + 0.18 * ridges[j]);
        const p = points[i].clone().addScaledVector(axis, r * Math.cos(angle))
          .addScaledVector(across, r * Math.sin(angle));
        const k = wood.vertex(p, bark.clone().multiplyScalar(0.57 + 0.8 * ridges[j] + 0.12 * random()));
        if (i) {
          const next = j === sides - 1 ? k + 1 - sides : k + 1;
          wood.quad(k - sides, next - sides, next, k, id ?? i);
        }
      }
    }
  }

  function leaf(base, heading, length, hue, id) {
    leaves++;
    const blade = heading.clone().addScaledVector(Y, random() - 0.65).normalize();
    const side = blade.clone().cross(Y).normalize().applyAxisAngle(blade, (random() - 0.5) * 2.6);
    const normal = side.clone().cross(blade);
    const green = new Color().setHSL(hue, 0.55, 0.105 + random() * 0.135);
    for (let i = 0; i <= 8; i++) {
      const t = i / 8;
      const width = length * 0.29 * Math.sin(Math.PI * t) ** 0.8;
      const mid = base.clone().addScaledVector(blade, length * t)
        .addScaledVector(Y, length * (0.23 * t - 0.43 * t * t));
      for (const offset of [-1, -0.032, 0.032, 1]) {
        const edge = Math.abs(offset) === 1;
        const p = mid.clone().addScaledVector(side, width * offset)
          .addScaledVector(normal, edge ? width * 0.32 : 0);
        const k = foliage.vertex(p, green.clone().multiplyScalar(edge ? 0.62 + t * 0.55 : 1.65));
        if (i && offset !== -1) foliage.quad(k - 5, k - 4, k, k - 1, id);
      }
    }
  }

  // Only draw the primitives supplied by Hazel. Push and pop preserve the
  // current point, just like a turtle graphics stack.
  let anchors = [], cursor, heading, camera, ring;
  // Vector identity joins the exact endpoints used by the mesh. Only
  // attachment points on the stem are nodes, not its tessellation rings.
  const graph = new Map();
  const joints = new Map();
  const stemEdges = new Map();
  function node(point, id, kind = "Node") {
    if (graph.has(id)) bad();
    const joint = { id, point, kind, up: [], down: [] };
    graph.set(id, joint);
    joints.set(point, joint);
    return joint;
  }
  function connect(id, a, b, points) {
    if (graph.has(id)) bad();
    const [low, high] = a.point.y < b.point.y ? [a, b] : [b, a];
    const edge = { id, kind: "Branch", points, up: [high], down: [low] };
    graph.set(edge.id, edge);
    low.up.push(edge);
    high.down.push(edge);
  }
  const stack = [];
  const bad = () => { throw new Error("Invalid scene command"); };
  let budget = 24000;
  for (const command of source.split(";")) {
    const [op, ...args] = command.trim().split(/\s+/);
    const identity = () => {
      const branch = args.shift(), node = args.shift();
      if (!/^B[0-9]+$/.test(branch) || !/^N[0-9]+$/.test(node)) bad();
      return [branch, node];
    };
    const color = () => {
      const hex = args.shift();
      if (!/^[0-9a-f]{6}$/i.test(hex)) bad();
      return parseInt(hex, 16);
    };
    const values = count => {
      const numbers = args.map(Number);
      if (args.length !== count || numbers.some(n => !Number.isFinite(n) || Math.abs(n) > 1e6)) bad();
      return numbers;
    };
    if (--budget < 0) bad();
    switch (op) {
      case "camera": camera = values(4).map(v => v / 1000); break;
      case "ring": ring = values(1)[0] / 1000; break;
      case "stem": {
        const rgb = color();
        const [r0, r1, n, dy, dx, dz] = values(6);
        if (!Number.isInteger(n) || n < 1 || (budget -= n) < 0) bad();
        anchors = Array.from({length: n + 1}, (_, i) =>
          new Vector3(dx * Math.sin(i / 4), i * dy, dz * Math.sin(i / 2.4)).multiplyScalar(0.001));
        limb(anchors, r0 / 1000, r1 / 1000, rgb);
        break;
      }
      case "move": {
        const index = Number(args.shift());
        cursor = anchors[index];
        if (!cursor || !Number.isInteger(index)) bad();
        if (index === 0) {
          if (!joints.has(cursor)) node(cursor, "base", "Trunk base");
        } else if (args.length) {
          const [branchId, nodeId] = identity();
          if (joints.has(cursor)) bad();
          node(cursor, nodeId);
          stemEdges.set(index, branchId);
        } else if (!joints.has(cursor)) bad();
        break;
      }
      case "push": stack.push([cursor, heading]); break;
      case "pop": [cursor, heading] = stack.pop() ?? bad(); break;
      case "tip": joints.get(cursor).kind = "Root tip"; tips++; break;
      case "blade": {
        const [length, hue] = values(2);
        joints.get(cursor).kind = "Leaf";
        const start = foliage.indexCount;
        const joint = joints.get(cursor);
        leaf(cursor, heading, length / 1000, hue / 360, joint.id);
        joint.surface = { start, count: foliage.indexCount - start };
        break;
      }
      case "tube": {
        const [branchId, nodeId] = identity();
        const rgb = color();
        const [azimuth, pitch, size, r0, r1, bend, n] = values(7);
        if (!Number.isInteger(n) || n < 1 || (budget -= n) < 0) bad();
        const angle = azimuth / 1000;
        const length = size / 1000;
        heading = radial(angle, pitch / 1000).normalize();
        const points = [cursor];
        for (let i = 1; i <= n; i++) {
          const t = i / n;
          const bow = Math.sin(Math.PI * t) * bend / 1000;
          const p = cursor.clone().addScaledVector(heading, t * length)
            .addScaledVector(Y, length * (bow + (random() - 0.5) * 0.065))
            .addScaledVector(radial(angle + Math.PI / 2, 0), length * (random() - 0.5) * 0.12);
          if (pitch < 0) p.y = Math.min(p.y, cursor.y - length * t * 0.16);
          points.push(p);
        }
        limb(points, r0 / 1000, r1 / 1000, rgb, branchId);
        const parent = joints.get(cursor);
        cursor = points.at(-1);
        const child = node(cursor, nodeId);
        connect(branchId, parent, child, points);
        break;
      }
      default: bad();
    }
  }
  if (stack.length || !camera || !ring) bad();
  if (!joints.has(anchors[0])) node(anchors[0], "base", "Trunk base");
  const stem = [];
  let last = 0;
  for (let i = 1; i < anchors.length; i++) {
    if (!joints.has(anchors[i])) continue;
    connect(stemEdges.get(i), joints.get(anchors[last]), joints.get(anchors[i]), anchors.slice(last, i + 1));
    for (let j = last + 1; j <= i; j++) stem[j] = stemEdges.get(i);
    last = i;
  }
  // Signed distance belongs to the rooted graph, independently of focus
  // and of the vertical coordinates used to draw the mesh.
  const base = graph.get("base");
  base.depth = 0;
  const queue = [base];
  for (const joint of queue) {
    for (const edge of [...joint.up, ...joint.down]) {
      const other = edge.up[0] === joint ? edge.down[0] : edge.up[0];
      if (other.depth !== undefined) continue;
      const sign = Math.sign(joint.depth) || (edge.up[0] === joint ? -1 : 1);
      edge.towardBase = joint;
      other.towardBase = edge;
      other.depth = joint.depth + sign;
      queue.push(other);
    }
  }
  return { graph, wood: wood.finish(stem), foliage: foliage.finish(), leaves, tips, camera, ring };
}
