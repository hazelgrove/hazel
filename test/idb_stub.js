// Minimal stubs for browser globals needed by Ezjs_idb module initialization
// and by view tests.
// The test suite runs in Node.js which lacks these browser APIs.
if (typeof window === "undefined") {
  globalThis.window = globalThis;
}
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
// Code editors attach document- and window-level listeners as they render
// (MenuListener), so view tests need these. js_of_ocaml reads `document`
// once at load time, so it must exist before the tests start.
if (typeof document === "undefined") {
  globalThis.document = {
    addEventListener: () => {},
    removeEventListener: () => {},
    getElementById: () => null,
  };
}
if (typeof globalThis.addEventListener === "undefined") {
  globalThis.addEventListener = () => {};
}
