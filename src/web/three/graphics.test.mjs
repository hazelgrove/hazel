import test from "node:test";
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";
import {runInNewContext} from "node:vm";

// Exercise the same runtime literal that HazelJit emits, in an isolated realm.
const source = readFileSync(new URL("../../language/dynamics/HazelJit.re", import.meta.url), "utf8")
  .match(/module Runtime = \{\s*let source = \{\|([\s\S]*?)\|\};/)[1];

function fixture() {
  const published = [];
  const runtime = runInNewContext(source, {
    performance, hazelInstallSurface:(...args) => published.push(args)
  });
  const {bind, host, call, callback, pure} = runtime.b;
  const install = (f, method = "install") => bind([host("Graphics"), surface =>
    call([surface, method, ["ticket", callback(f)]])]);
  return {published, runtime, install, bind, host, call, pure};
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
