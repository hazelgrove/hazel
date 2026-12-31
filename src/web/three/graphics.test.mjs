import test from "node:test";
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {runInNewContext} from "node:vm";

// Exercise the same runtime literal that HazelJit emits, in an isolated realm.
const source = readFileSync(new URL("../../language/dynamics/HazelJit.re", import.meta.url), "utf8")
  .match(/module Runtime = \{\s*let source = \{\|([\s\S]*?)\|\};/)[1];

function fixture(receive) {
  const published = [], batches = [];
  const runtime = runInNewContext(source, {
    performance, hazelInstallSurface:(...args) => {
      published.push(args);
      return effects => receive ? receive(args[0], effects) : batches.push(effects);
    }
  });
  const {bind, host, call, callback, pure} = runtime.b;
  const install = (f, method = "install", ticket = "ticket") => bind([host("Graphics"), surface =>
    call([surface, method, [ticket, callback(f)]])]);
  return {published, batches, runtime, install, bind, host, call, pure};
}

test("installation commits once and a failed continuation publishes nothing", () => {
  const {published, runtime, install, bind, host, pure} = fixture();
  const command = install(x => pure(x + 1));
  assert.throws(() => runtime.stageJS(bind([command, () => host("window")])), /unknown graphics host/);
  const staged = runtime.stageJS(command);
  assert.equal(published.length, 0);
  staged.commit();
  staged.commit();
  assert.equal(published.length, 1);
  const [[ticket, respond]] = published;
  assert.equal(ticket, "ticket");
  assert.equal(respond(2), 3);
});

test("untrusted receivers, methods and nested installations are rejected", () => {
  const {published, runtime, install, call, pure} = fixture();
  assert.throws(() => runtime.stageJS(call([{}, "install", []])), /unsupported graphics/);
  assert.throws(() => runtime.stageJS(install(pure, "other")), /unsupported graphics/);
  runtime.stageJS(install(() => install(pure))).commit();
  const [[, respond]] = published;
  const before = [runtime.fuel, runtime.deadline, runtime.depth];
  assert.throws(() => respond(0), /unsupported graphics/);
  assert.deepEqual([runtime.fuel, runtime.deadline, runtime.depth], before);
  assert.equal(published.length, 1);
});

test("camera calls commit in order only after a successful surface callback", () => {
  const {published, batches, runtime, install, bind, host, call, pure} = fixture();
  const effect = (name, args) => bind([host("Graphics"), surface => call([surface, name, args])]);
  const eye = {x:1,y:2,z:3}, target = {x:0,y:0,z:0};
  const pose = effect("setCamera", [eye,target]);
  assert.throws(() => runtime.stageJS(pose), /unsupported graphics/);
  runtime.stageJS(install(next => bind([pose, () => next]))).commit();
  const respond = published[0][1];
  for (const bad of [host("window"), effect("setCamera", [eye,{...target,y:NaN}]),
    effect("setOrbit", [true,Infinity]), effect("resetCamera", [1]), effect("dispose", [])]) {
    assert.throws(() => respond(bad), /graphics|camera/);
    assert.equal(batches.length, 0);
  }
  const orbit = effect("setOrbit", [true,2]);
  assert.equal(respond(bind([effect("resetCamera", []), () => bind([orbit, () => pure(7)])])), 7);
  eye.x = 9;
  assert.deepEqual(JSON.parse(JSON.stringify(batches)), [[
    {method:"setCamera", eye:{x:1,y:2,z:3}, target},
    {method:"resetCamera"}, {method:"setOrbit", enabled:true, speed:2}
  ]]);
});

test("interleaved callbacks retain their own surface", () => {
  const calls = [];
  const {published, runtime, install, bind, host, call} = fixture((ticket, batch) =>
    calls.push([ticket, batch[0].speed]));
  const spin = speed => bind([host("Graphics"), surface => call([surface, "setOrbit", [true, speed]])]);
  for (const ticket of ["first", "second"]) runtime.stageJS(install(spin, "install", ticket)).commit();
  const [[, first], [, second]] = published;
  second(3);
  first(1);
  second(2);
  assert.deepEqual(calls, [["second", 3], ["first", 1], ["second", 2]]);
});

test("controls and projection commit together only for valid numeric inputs", () => {
  const {published, batches, runtime, install, bind, host, call, pure} = fixture();
  const command = (method, args) => bind([host("Graphics"), surface => call([surface, method, args])]);
  const controls = command("setControls", [1,2,3,true,2,36]);
  const lens = command("setPerspective", [1.5,45,0.1,90]);
  runtime.stageJS(install(next => bind([controls, () => next]))).commit();
  const respond = published[0][1];
  for (const [method, args] of [
    ["setControls", [Infinity,2,3,true,2,36]], ["setControls", [1,2,3,1,2,36]],
    ["setControls", [1,2,3,false,36,2]], ["setControls", [1,2,3,true,0,3]],
    ["setPerspective", [0,45,0.1,90]], ["setPerspective", [1,180,0.1,90]],
    ["setPerspective", [1,45,2,2]], ["setPerspective", [1,45,0.1,NaN]]
  ]) assert.throws(() => respond(command(method, args)), /unsupported graphics/);
  assert.equal(batches.length, 0);
  assert.equal(respond(bind([lens, () => pure("ok")])), "ok");
  assert.deepEqual(JSON.parse(JSON.stringify(batches)), [[
    {method:"setControls", rotate:1, zoom:2, pan:3, focus:true, closest:2, farthest:36},
    {method:"setPerspective", aspect:1.5, degrees:45, near:0.1, far:90}
  ]]);
});
