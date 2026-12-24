// Minimal stubs for browser globals needed by Ezjs_idb module initialization.
// The test suite runs in Node.js which lacks these browser APIs.
if (typeof window === "undefined") {
  globalThis.window = globalThis;
}
// An empty page. js_of_ocaml keeps `document` as it is when the test bundle
// loads, so it has to exist by then for tests to build views that attach
// listeners to it; a test that needs elements on the page puts them in.
if (typeof document === "undefined") {
  globalThis.addEventListener ??= () => {};
  globalThis.HTMLElement ??= class HTMLElement {};
  globalThis.document = {
    addEventListener: () => {},
    getElementById: () => null,
    getElementsByClassName: () => [],
    querySelector: () => null,
    querySelectorAll: () => [],
    activeElement: null,
  };
}
// Nothing here lays a page out, so what is observed is reported when a test
// says that the page is laid out (FakePage.lay_out).
if (typeof ResizeObserver === "undefined") {
  const observers = new Set();
  globalThis.ResizeObserver = class {
    constructor(report) {
      this.report = report;
      this.observed = [];
      observers.add(this);
    }
    observe(target) {
      this.observed.push({target});
    }
    unobserve(target) {
      this.observed = this.observed.filter(e => e.target !== target);
    }
    disconnect() {
      this.observed = [];
    }
  };
  globalThis.layOutPage = () => {
    for (const o of observers) {
      const entries = o.observed;
      o.observed = [];
      if (entries.length > 0) o.report(entries, o);
    }
  };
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

// js_of_ocaml prints with fs.writeSync, which fails with EAGAIN when a pipe is
// full, rather than waiting, once console.log has made the pipe non-blocking.
// "run_tests list" prints enough for that. Files have no handle to set.
for (const stream of [process.stdout, process.stderr]) {
  stream._handle?.setBlocking?.(true);
}
