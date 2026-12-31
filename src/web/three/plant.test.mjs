import assert from "node:assert/strict";
import test from "node:test";
import { layout } from "./diagram.mjs";
import { draw } from "./plant.mjs";

test("the canopy and bare roots share a ground level", () => {
  const { graph, wood, foliage, leaves, tips } = draw([
    "camera 6000 2700 16200 1050", "ring 2900", "stem 795031 270 36 24 160 120 70",
    "move 7 B1 N1", "tube B32 N32 795031 0 480 1120 77 2 -90 9", "blade 420 80",
    "move 0", "tube B48 N48 966039 0 -2300 800 98 2 115 5", "tip"
  ].join(";"));
  assert.equal(leaves, 1);
  assert.deepEqual(graph.get("N32").surface, {start:0, count:foliage.index.count});
  assert.ok(foliage.userData.targets.every(id => id === "N32"));
  assert.equal(graph.get("N48").surface, undefined);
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


const sample = attachment => draw([
  "camera 6000 2700 16200 1050", "ring 2900", "stem 795031 270 36 14 160 120 70",
  "move 7 B1 N1", "move 14 B2 N2", "move " + attachment,
  "tube B32 N42 795031 0 480 1120 77 2 -90 9", "blade 420 80",
  "move 0", "tube B48 N51 966039 0 -2300 800 98 2 115 5", "tip"
].join(";"));

test("reattachment preserves both cursor identities and changes adjacency", () => {
  const before = sample(7).graph;
  const after = sample(14).graph;
  assert.equal(before.get("B32").down[0].id, "N1");
  assert.equal(after.get("B32").down[0].id, "N2");
  for (const graph of [before, after]) {
    assert.equal(graph.get("B32").up[0], graph.get("N42"));
    assert.equal(graph.get("N42").kind, "Leaf");
    assert.equal(graph.get("N51").kind, "Root tip");
    for (const focus of graph.values()) {
      const { items, links } = layout(focus, 2, 2);
      assert.deepEqual([items[0].object, items[0].x, items[0].y], [focus, 0, 0]);
      for (const [a, b] of links) {
        assert.notEqual(Boolean(a.object.points), Boolean(b.object.points));
        assert.ok(a.object[b.y < a.y ? "up" : "down"].includes(b.object));
        assert.ok(b.size < a.size);
      }
    }
  }
});

test("each depth limit counts branches independently", () => {
  const base = sample(14).graph.get("base");
  const visible = (up, down) => layout(base, up, down).items.map(i => i.object.id);
  assert.deepEqual(visible(1, 1), ["base","B1","N1","B48","N51"]);
  assert.deepEqual(visible(2, 1), ["base","B1","N1","B2","N2","B48","N51"]);
});

test("batched triangle IDs resolve to the correct graph objects", () => {
  const { wood, foliage, graph } = sample(7);
  for (const mesh of [wood, foliage]) {
    assert.equal(mesh.userData.targets.length, mesh.index.count / 3);
    for (const id of mesh.userData.targets) {
      assert.equal(graph.get(id).kind, mesh === wood ? "Branch" : "Leaf");
    }
  }
  assert.equal(wood.userData.targets[0], "B1");
  assert.equal(wood.userData.targets.at(-1), "B48");
  assert.equal(foliage.userData.targets[0], "N42");
});

test("path to the base alternates branches and joints at signed depths", () => {
  const { graph } = sample(14);
  const path = id => {
    const ids = [];
    for (let item = graph.get(id); item; item = item.towardBase) ids.push(item.id);
    return ids;
  };
  assert.deepEqual(path("N42"), ["N42","B32","N2","B2","N1","B1","base"]);
  assert.deepEqual(path("B48"), ["B48","base"]);
  assert.deepEqual(path("N51"), ["N51","B48","base"]);
  assert.deepEqual(["N42","N2","N1","base","N51"].map(id => graph.get(id).depth), [3,2,1,0,-1]);
});
