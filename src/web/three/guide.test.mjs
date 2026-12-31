import test from "node:test";
import assert from "node:assert/strict";
import {readFileSync} from "node:fs";

const read = path => readFileSync(new URL(path, import.meta.url), "utf8").replace(/\r\n/g, "\n");
// Ignore indentation, but keep spaces inside literals such as the Space key.
const normalize = text => text.trim().replace(/^[ \t]+/gm, "");
const slide = normalize(read("../www/tree.hz"));
const guide = read("../../../docs/js-to-hazel.md");

// The introductory Keys program is standalone. The remaining snippets
// quote the live slide, including the examples about the graphics host.
test("the conversion guide quotes the current Tree slide", () => {
  const examples = guide.split("## Before and after conversion\n")[1];
  const blocks = [...examples.matchAll(/^```hazel\n([\s\S]*?)^```$/gm)];
  assert.ok(blocks.length, "missing Hazel examples");
  for (const [, code] of blocks) {
    assert.ok(slide.includes(normalize(code)), "Update the guide excerpt:\n" + code);
  }
});

test("a two-space string cannot stand in for the Space key", () => {
  assert.notEqual(normalize('key == " "'), normalize('key == "  "'));
});
