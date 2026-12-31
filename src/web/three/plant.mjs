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

export function grow() {
  // Repeatable branching keeps the specimen stable across edits and reloads.
  let seed = 137;
  const random = () => (seed = seed * 16807 % 2147483647) / 2147483647;
  const wood = surface(), foliage = surface();
  let leaves = 0, tips = 0;

  // Carry a ring frame along the branch so ridges run lengthwise.
  function limb(points, r0, r1, root) {
    const sides = r0 > 0.09 ? 18 : r0 > 0.024 ? 9 : 5;
    const bark = new Color(root ? 0x966039 : 0x795031).multiplyScalar(0.76 + random() * 0.42);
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

  function leaf(base, heading) {
    leaves++;
    const length = 0.38 + random() * 0.28;
    const blade = heading.clone().addScaledVector(Y, random() - 0.65).normalize();
    const side = blade.clone().cross(Y).normalize().applyAxisAngle(blade, (random() - 0.5) * 2.6);
    const normal = side.clone().cross(blade);
    const green = new Color().setHSL(0.2 + random() * 0.105, 0.55, 0.105 + random() * 0.135);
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

  // Split an integer quota between children. Only terminal shoots carry a
  // leaf, and only terminal roots count as tips.
  function fork(base, angle, slope, length, count, root) {
    const radius = n => (root ? 0.009 : 0.018) * n ** 0.59;
    const direction = radial(angle, slope).normalize();
    const points = [base];
    const segments = count > 10 ? 9 : 5;
    for (let i = 1; i <= segments; i++) {
      const t = i / segments;
      const bend = Math.sin(Math.PI * t) * (root ? 0.115 : -0.09);
      const p = base.clone().addScaledVector(direction, t * length)
        .addScaledVector(Y, length * (bend + (random() - 0.5) * 0.065))
        .addScaledVector(radial(angle + Math.PI / 2, 0), length * (random() - 0.5) * 0.12);
      if (root) p.y = Math.min(p.y, base.y - length * t * 0.16);
      points.push(p);
    }
    const end = points.at(-1);
    limb(points, radius(count), count === 1 ? 0.002 : radius(count) * 0.73, root);
    if (count === 1) {
      if (root) tips++;
      else leaf(end, direction);
      return;
    }
    const left = Math.round(count * (0.36 + 0.28 * random()));
    for (const sign of [-1, 1]) {
      const lateral = sign * (0.28 + 0.84 * random());
      const pitch = root ? -0.28 - random() * 1.6 : 0.12 + random() * 1.45;
      fork(end, angle + lateral, pitch, length * (0.66 + random() * 0.22),
        sign < 0 ? left : count - left, root);
    }
  }

  const trunk = Array.from({length: 25}, (_, i) =>
    new Vector3(0.12 * Math.sin(i / 4), i * 0.16, 0.07 * Math.sin(i / 2.4)));
  limb(trunk, 0.27, 0.036, false);
  for (let i = 0; i < 12; i++) {
    const angle = i * 2.39996;
    const height = Math.round(7 + i * 17 / 11);
    fork(trunk[height], angle, 0.48 + i * 0.1, 1.12 - i * 0.054, i < 5 ? 12 : 11, false);
    fork(trunk[0], angle, i % 3 === 0 ? -2.3 : -0.32 - random() * 0.58,
      0.76 + random() * 0.28, i < 6 ? 69 : 68, true);
  }
  return { wood: wood.finish(), foliage: foliage.finish(), leaves, tips };
}
