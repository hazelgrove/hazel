// node --test bench/scaling/test_typing.js
const test = require("node:test");
const assert = require("node:assert/strict");
const { settledZero } = require("./typing.js");

for (const folded of [false, true]) {
  test(`wait for a settled zero in the ${folded ? "folded bar" : "result"}`, () => {
    const status = {};
    const value = folded ? {} : status;
    const elements = folded
      ? { "#dynamics": status, ".program-value .value": value }
      : { ".result": value };
    const classes = (...names) => ({ contains: name => names.includes(name) });
    global.document = { querySelector: selector => elements[selector] };
    try {
      value.innerText = "0";
      status.classList = folded ? classes("ok", "running") : classes("pending");
      assert.ok(!settledZero());
      status.classList = classes("ok");
      assert.ok(settledZero());
      value.innerText = "10";
      assert.ok(!settledZero());
    } finally {
      delete global.document;
    }
  });
}
