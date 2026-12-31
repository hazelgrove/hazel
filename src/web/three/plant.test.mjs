import assert from "node:assert/strict";
import test from "node:test";
import { grow } from "./plant.mjs";

test("the canopy and bare roots share a ground level", () => {
  const { wood, foliage, leaves, tips } = grow();
  assert.equal(leaves, 137);
  assert.equal(tips, leaves * 6);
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
