import { BufferGeometry, Color, Float32BufferAttribute, Vector3 } from "three";

const Y = new Vector3(0, 1, 0);
const radial = (a, y) => new Vector3(Math.cos(a), y, Math.sin(a));

// Batch the stem, woody forks and rootlets together; a mesh per twig would
// require thousands of draw calls even when the camera is far away.
function surface() {
  const positions = [], colors = [], indices = [];
  return {
    vertex(p, color) {
      positions.push(p.x, p.y, p.z);
      colors.push(color.r, color.g, color.b);
      return positions.length / 3 - 1;
    },
    quad(a, b, c, d) {
      indices.push(a, b, c, a, c, d);
    },
    finish() {
      const mesh = new BufferGeometry();
      mesh.setAttribute("position", new Float32BufferAttribute(positions, 3));
      mesh.setAttribute("color", new Float32BufferAttribute(colors, 3));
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
  function limb(points, r0, r1, rgb) {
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
          wood.quad(k - sides, next - sides, next, k);
        }
      }
    }
  }

  function leaf(base, heading, length, hue) {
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
        if (i && offset !== -1) foliage.quad(k - 5, k - 4, k, k - 1);
      }
    }
  }

  // Only draw the primitives supplied by Hazel. Push and pop preserve the
  // current point, just like a turtle graphics stack.
  let anchors = [], cursor, heading, camera, ring;
  const stack = [];
  const bad = () => { throw new Error("Invalid scene command"); };
  let budget = 24000;
  for (const command of source.split(";")) {
    const [op, ...args] = command.trim().split(/\s+/);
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
      case "move": cursor = anchors[values(1)[0]]; break;
      case "push": stack.push([cursor, heading]); break;
      case "pop": [cursor, heading] = stack.pop() ?? bad(); break;
      case "tip": tips++; break;
      case "blade": {
        const [length, hue] = values(2);
        leaf(cursor, heading, length / 1000, hue / 360);
        break;
      }
      case "tube": {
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
        limb(points, r0 / 1000, r1 / 1000, rgb);
        cursor = points.at(-1);
        break;
      }
      default: bad();
    }
  }
  if (stack.length || !camera || !ring) bad();
  return { wood: wood.finish(), foliage: foliage.finish(), leaves, tips, camera, ring };
}
