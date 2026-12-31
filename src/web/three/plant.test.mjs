import assert from "node:assert/strict";
import test from "node:test";
import { draw, validMarker } from "./plant.mjs";

const list = xs => xs.reduceRight((t,h) => ({h,t}), null);
function sample(attachment, change = s => s, plan = p => p) {
  const node = (id,depth,kind="Node") => ({id,depth,kind});
  const children = {
    base:["B1"], N1:attachment === 7 ? ["B2","B32"] : ["B2"],
    N2:attachment === 7 ? [] : ["B32"]
  };
  const at = (joint, p, toward = null) => ({
    ...joint, position:{c:"At",v:p}, height:p.y, toward,
    up:joint.depth < 0 ? toward : list(children[joint.id] ?? []),
    down:joint.depth === 0 ? list(["B48"]) : joint.depth > 0 ? toward : null,
    geometry:{c:joint.kind === "Leaf" ? "LeafMesh" : "NodePoint"}
  });
  const scene = {
    camera:{x:6,y:2,z:16,target:1}, ring:list([0,1,2].map(x => ({x,y:0,z:x%2}))), seed:1,
    origin:at(node("base",0,"Trunk base"), {x:0,y:0,z:0}),
    strokes:list([
      {edge:"B1", parent:"base", node:node("N1",1)},
      {edge:"B2", parent:"N1", node:node("N2",2)},
      {edge:"B32", parent:attachment === 7 ? "N1":"N2", node:node("N42",attachment === 7 ? 2:3,"Leaf")},
      {edge:"B48", parent:"base", node:node("N51",-1,"Root tip")}
    ])
  };
  return draw(change(scene), (event,{stroke, origin, seed}) => {
    assert.equal(event,"Tessellate");
    const end = {x:0,y:stroke.node.depth,z:0};
    const row = p => [0,1,2].map(x => ({point:{...p,x},red:0.2158605,green:1.65,blue:0.007}));
    const vertices = list([...row(origin),...row(end)]);
    const faces = [[0,1,4],[0,4,3],[1,2,5],[1,5,4],[2,0,3],[2,3,5]].map(([a,b,c_index])=>({a,b,c_index}));
    const surface = {vertices, faces:list(faces)};
    const [upper, lower] = end.y > origin.y ? [stroke.node.id,stroke.parent] : [stroke.parent,stroke.node.id];
    const edge = {id:stroke.edge, kind:"Branch", glyph:{c:"BranchDiamond"}, depth:0,
      height:Math.min(end.y,origin.y), position:{c:"Along",v:list([origin,end])},
      geometry:{c:"BranchLine"}, up:list([upper]), down:list([lower]), toward:list([stroke.parent])};
    const entries = list([edge, at(stroke.node, end, list([edge.id]))]);
    const draws = [{owner:edge.id, layer:{c:"Shared"}, buffer:surface}];
    if (stroke.node.kind === "Leaf") draws.push({owner:stroke.node.id,
      layer:{c:"Retained"}, buffer:{...surface, faces:list(faces.slice(0,4))}});
    return plan({entries, draws:list(draws), seed:seed+1});
  });
}

test("mesh ranges identify only their owner's triangles", () => {
  const {graph,connections,caps} = sample(14);
  assert.deepEqual(graph.get("N42").surface,{start:0,count:caps.index.count});
  assert.equal(graph.get("N51").surface,undefined);
  for (const mesh of [connections,caps]) {
    for (const attr of Object.values(mesh.attributes)) assert.ok(attr.array.every(Number.isFinite));
    assert.ok(mesh.index.array.every(i => i < mesh.attributes.position.count));
    assert.equal(mesh.userData.targets.length,mesh.index.count/3);
  }
  assert.equal(connections.index.count,4*3*6);
  assert.equal(caps.index.count,2*6);
  assert.ok(caps.userData.targets.every(id=>id==="N42"));
  assert.equal(connections.userData.targets[0],"B1");
  assert.equal(connections.userData.targets.at(-1),"B48");
});

test("invalid scene inputs are rejected", () => {
  assert.throws(() => sample(14, s => ({...s,ring:Infinity})));
  assert.throws(() => sample(14, s => ({...s,origin:{...s.origin,id:"N1"}})));
  assert.throws(() => sample(14, s => ({...s,strokes:s.strokes.t})));
  assert.throws(() => sample(14, s => {s.strokes.t=s.strokes;return s;}));
  assert.throws(() => sample(14, undefined, p => {p.entries.h.down = list(["absent"]); return p;}));
  assert.throws(() => sample(14, undefined, p => {p.entries.h.toward = list(["absent"]); return p;}));
  assert.throws(() => sample(14, undefined, p => {p.draws.h.owner = "absent"; return p;}));
  assert.throws(() => sample(14, undefined, p => {p.draws.h.layer.c = "absent"; return p;}));
});

test("the plan controls geometry, height and picking ownership independently", () => {
  const {lookup, connections} = sample(14, undefined, p => {
    p.entries.h.height = 2.75;
    p.entries.t.h.geometry = {c:"NodePoint"};
    p.draws.h.owner = p.entries.t.h.id;
    return p;
  });
  assert.equal(lookup("B48").height, 2.75);
  assert.equal(lookup("N42").geometry.c, "NodePoint");
  assert.deepEqual(lookup("N42").toward, list(["B32"]));
  assert.deepEqual(lookup("base").down, list(["B48"]));
  assert.equal(connections.userData.targets.at(-1), "N51");
});

test("reattachment preserves both cursor identities and changes adjacency", () => {
  const before = sample(7).lookup;
  const after = sample(14).lookup;
  assert.deepEqual(before("B32").down, list(["N1"]));
  assert.deepEqual(after("B32").down, list(["N2"]));
  assert.deepEqual(before("N1").up, list(["B2","B32"]));
  assert.deepEqual(after("N1").up, list(["B2"]));
  for (const lookup of [before, after]) {
    assert.deepEqual(lookup("B32").up, list(["N42"]));
    assert.equal(lookup("N42").kind, "Leaf");
    assert.equal(lookup("N51").kind, "Root tip");
  }
});

test("lookup returns the original snapshot including geometry and ordered links", () => {
  let expected;
  const {graph, lookup} = sample(7, undefined, plan => {
    const joint = plan.entries.t.h;
    if (joint.id === "N1") {
      joint.up = list(["B32","B2"]);
      expected = joint;
    }
    return plan;
  });
  assert.equal(lookup("N1"), expected);
  assert.deepEqual(lookup("N1").up, list(["B32","B2"]));
  assert.deepEqual(lookup("N1").position.v, {x:0,y:1,z:0});
  assert.equal(graph.set, undefined);
  assert.throws(() => lookup("missing"), /Invalid scene data/);
  assert.throws(() => sample(14, s => {s.origin.up = null; return s;}));
  assert.throws(() => sample(14, s => {s.origin.up.t = s.origin.up; return s;}));
});

test("path to the base alternates branches and joints at signed depths", () => {
  const { lookup } = sample(14);
  const path = id => {
    const ids = [];
    while (id) { ids.push(id); id = lookup(id).toward?.h; }
    return ids;
  };
  assert.deepEqual(path("N42"), ["N42","B32","N2","B2","N1","B1","base"]);
  assert.deepEqual(path("B48"), ["B48","base"]);
  assert.deepEqual(path("N51"), ["N51","B48","base"]);
  assert.deepEqual(["N42","N2","N1","base","N51"].map(id => lookup(id).depth), [3,2,1,0,-1]);
});

test("linear vertex colors retain bright values up to the Float32 upload", () => {
  const {connections, caps} = sample(14);
  for (const mesh of [connections, caps]) {
    const color = mesh.getAttribute("color");
    assert.equal(color.count, mesh.getAttribute("position").count);
    assert.deepEqual([...color.array.slice(0,3)], [0.2158605,1.65,0.007].map(Math.fround));
  }
  for (const red of [NaN, Infinity, 101, "1"]) {
    assert.throws(() => sample(14, undefined, plan => {
      plan.draws.h.buffer.vertices.h.red = red;
      return plan;
    }), /Invalid scene data/);
  }
});

test("triangle indices refer to vertices of their own buffer", () => {
  for (const key of ["a","b","c_index"]) for (const bad of [6,-1,1.5]) {
    assert.throws(() => sample(14, undefined, plan => {
      plan.draws.h.buffer.faces.h[key] = bad;
      return plan;
    }), /Invalid scene data/);
  }
});

test("editable markers have bounded subdivisions before Three.js allocation", () => {
  const ball = {radius:0.135, slices:16, stacks:12};
  const tube = {radius:0.066, segments:32, sides:8};
  assert.ok(validMarker({c:"Surface"}));
  assert.ok(validMarker({c:"Ball",v:ball}));
  assert.ok(validMarker({c:"Tube",v:tube}));
  for (const bad of [10000,65,0,1.5,Infinity,NaN]) {
    for (const key of ["slices","stacks"]) assert.ok(!validMarker({c:"Ball",v:{...ball,[key]:bad}}));
    for (const key of ["segments","sides"]) assert.ok(!validMarker({c:"Tube",v:{...tube,[key]:bad}}));
  }
  assert.ok(!validMarker({c:"Tube",v:{...tube,radius:Infinity}}));
});
