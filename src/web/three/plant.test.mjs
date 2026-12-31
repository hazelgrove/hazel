import assert from "node:assert/strict";
import test from "node:test";
import { draw } from "./plant.mjs";

test("the canopy and bare roots share a ground level", () => {
  const { wood, foliage, leaves, tips } = draw([
    "camera 6000 2700 16200 1050", "ring 2900", "stem 795031 270 36 24 160 120 70",
    "move 7", "tube 795031 0 480 1120 77 2 -90 9", "blade 420 80",
    "move 0", "tube 966039 0 -2300 800 98 2 115 5", "tip"
  ].join(";"));
  assert.equal(leaves, 1);
  assert.equal(tips, 1);
  for (const mesh of [wood, foliage]) {
    for (const attr of Object.values(mesh.attributes)) {
      assert.ok(attr.array.every(Number.isFinite));
    }
    assert.ok(mesh.index.array.every(i => i < mesh.attributes.position.count));
    mesh.computeBoundingBox();
  }
  assert.ok(foliage.boundingBox.min.y > 0);
  assert.ok(wood.boundingBox.min.y < 0 && wood.boundingBox.max.y > 0);
});

test("invalid or unbounded geometry is rejected", () => {
  assert.throws(() => draw("stem 795031 270 36 999999 160 120 70"));
  assert.throws(() => draw("pop"));
  assert.throws(() => draw("camera Infinity 0 0 0"));
});
