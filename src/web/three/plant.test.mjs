import assert from "node:assert/strict";
import test from "node:test";
import { draw, overlayGeometry, list as bounded } from "./plant.mjs";

const list = xs => xs.reduceRight((t,h) => ({h,t}), null);
function sample(change = s => s, plan = p => p) {
  const point = y => ({x:0,y,z:0});
  const scene = {
    ring:list([0,1,2].map(x => ({x,y:0,z:x%2}))),
    work:list([
      ["B1","N1",0,1], ["B2","N2",1,2], ["B32","N42",2,3], ["B48","N51",0,-1]
    ])
  };
  let expected = scene.work, offset = 0;
  return draw(change(scene), (event, work) => {
    assert.equal(event,"Tessellate");
    assert.equal(work,expected);
    expected = work.t;
    const [id,owner,from,to] = work.h;
    const origin = point(from), end = point(to);
    const row = p => [0,1,2].map(x => ({point:{...p,x},red:0.2158605,green:1.65,blue:0.007}));
    const vertices = list([...row(origin),...row(end)]);
    const place = (owner, count) => {
      const cells = [[0,1,4],[0,4,3],[1,2,5],[1,5,4],[2,0,3],[2,3,5]];
      const faces = cells.slice(0,count).map(([a,b,c]) =>
        ({owner, a:a+offset, b:b+offset, c_index:c+offset}));
      offset += 6;
      return {vertices, faces:list(faces)};
    };
    const draws = [place(id,6)];
    if (owner === "N42") draws.push(place(owner,4));
    return plan({draws:list(draws), next:expected ? list([expected]) : null});
  });
}

test("mesh ranges identify only their owner's triangles", () => {
  const {body} = sample();
  for (const attr of Object.values(body.attributes)) assert.ok(attr.array.every(Number.isFinite));
  assert.ok(body.index.array.every(i => i < body.attributes.position.count));
  assert.equal(body.userData.targets.length, body.index.count / 3);
  assert.deepEqual([...body.index.array.slice(54,57)], [18,19,22]);
  assert.equal(body.index.count, (4 * 6 + 4) * 3);
  assert.deepEqual(body.userData.targets.slice(17,23), ["B32","N42","N42","N42","N42","B48"]);
});

test("invalid scene inputs are rejected", () => {
  assert.throws(() => sample(s => ({...s,ring:Infinity})));
  assert.throws(() => sample(undefined, p => {p.next = list([{},{}]); return p;}));
  assert.throws(() => sample(undefined, p => {p.draws.h.faces.h.owner = ""; return p;}));
  assert.throws(() => sample(undefined, p => {p.draws.h.vertices.h.point.x = Infinity; return p;}));
});

test("linear vertex colors retain bright values up to the Float32 upload", () => {
  const {body} = sample();
  const color = body.getAttribute("color");
  assert.equal(color.count, body.getAttribute("position").count);
  assert.deepEqual([...color.array.slice(0,3)], [0.2158605,1.65,0.007].map(Math.fround));
  for (const red of [NaN, Infinity, 101, "1"]) {
    assert.throws(() => sample(undefined, plan => {
      plan.draws.h.vertices.h.red = red;
      return plan;
    }), /Invalid scene data/);
  }
});

test("triangle indices refer to vertices of their own buffer", () => {
  assert.throws(() => sample(undefined, plan => {
    if (plan.draws.t) plan.draws.t.h.faces.h.a = 0;
    return plan;
  }), /Invalid scene data/);
  for (const key of ["a","b","c_index"]) for (const bad of [6,-1,1.5]) {
    assert.throws(() => sample(undefined, plan => {
      plan.draws.h.faces.h[key] = bad;
      return plan;
    }), /Invalid scene data/);
  }
});

test("overlays retain leaf vertices independently of the pick mesh", () => {
  let leaf;
  const {body} = sample(undefined, p => {
    if (p.draws.t) leaf = {
      vertices:p.draws.t.h.vertices,
      faces:list([[0,1,4],[0,4,3],[1,2,5],[1,5,4]].map(([a,b,c_index])=>({owner:"",a,b,c_index})))
    };
    return p;
  });
  const form = {center:{x:0,y:0,z:0}, scale:1, buffer:leaf};
  const {geometry} = overlayGeometry(form);
  assert.equal(geometry.index.count, 12);
  assert.deepEqual(geometry.attributes.position.array, body.attributes.position.array.slice(54,72));
  assert.equal(geometry.attributes.color, undefined);
  geometry.dispose();
  assert.equal(body.attributes.position.count, 30);
  for (const scale of [0,Infinity,-1,10001]) assert.throws(() => overlayGeometry({...form, scale}));
  assert.throws(() => overlayGeometry({...form, center:{x:0,y:NaN,z:0}}));
  const vertices = list(Array(513).fill(leaf.vertices.h));
  assert.throws(() => overlayGeometry({...form, buffer:{...leaf, vertices}}));
  assert.throws(() => Array.from(bounded(list(Array(129).fill(form)),128)));
});
