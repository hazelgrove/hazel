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
      for (const text of ["0\u200b", " 0\u200b\n"]) {
        value.innerText = text;
        assert.ok(settledZero());
      }
      for (const text of ["10", "10\u200b", "\u200b", "0\u200b0"]) {
        value.innerText = text;
        assert.ok(!settledZero());
      }
      value.innerText = "0\u200b";
      status.classList = classes("ok", "running");
      assert.ok(!settledZero());
    } finally {
      delete global.document;
    }
  });
}
