// Minimal stubs for browser globals the tests need.
// The test suite runs in Node.js which lacks these browser APIs.
if (typeof window === "undefined") {
  globalThis.window = globalThis;
}
// Js_of_ocaml reads document once, as its module initializes. Drawing the code
// editor adds listeners to both (MenuListener), which no test needs to fire.
globalThis.document ??= {addEventListener: () => {}};
globalThis.addEventListener ??= () => {};
if (typeof IDBKeyRange === "undefined") {
  globalThis.IDBKeyRange = {
    only: () => ({}),
    bound: () => ({}),
    lowerBound: () => ({}),
    upperBound: () => ({}),
  };
}
if (typeof indexedDB === "undefined") {
  globalThis.indexedDB = {open: () => ({result: null})};
}

// js_of_ocaml prints with fs.writeSync, which fails with EAGAIN when a pipe is
// full, rather than waiting, once console.log has made the pipe non-blocking.
// "run_tests list" prints enough for that. Files have no handle to set.
for (const stream of [process.stdout, process.stderr]) {
  stream._handle?.setBlocking?.(true);
}
