// Optional preload for finding the source of edit failures. Link with
// HAZEL_TEST_SOURCE_MAP=--source-map, then run with
// NODE_OPTIONS="--require=$PWD/test/edit-traces.cjs" test/run_node.sh test 'Edit Sequence'
// Node's --enable-source-maps does not read dune's indexed map.
const { readFileSync } = require("node:fs");
const { SourceMap } = require("node:module");

process.env.OCAMLRUNPARAM = "b";
Error.stackTraceLimit = 40;

let map;
function sourceMap(file) {
  const text = readFileSync(file, "utf8");
  const marker = "//# sourceMappingURL=data:application/json;base64,";
  const start = text.lastIndexOf(marker);
  if (start < 0) return null;
  const data = text.slice(start + marker.length);
  return new SourceMap(JSON.parse(Buffer.from(data, "base64")));
}

function location(frame) {
  const file = frame.getFileName();
  if (!file?.endsWith("haz3ltest.bc.js")) return frame.toString();
  if (map === undefined) map = sourceMap(file);
  const entry = map?.findEntry(frame.getLineNumber() - 1, frame.getColumnNumber() - 1);
  if (!entry?.originalSource) return frame.toString();
  const path = entry.originalSource.replace(/^.*\/(src|test)\//, "$1/");
  return path + ":" + (entry.originalLine + 1) + ":" + (entry.originalColumn + 1);
}

Error.prepareStackTrace = (error, frames) =>
  [error.toString(), ...frames.map(frame => "    at " + location(frame))].join("\n");
