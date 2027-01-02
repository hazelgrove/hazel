// Minimal stubs for browser globals needed by Ezjs_idb module initialization.
// The test suite runs in Node.js which lacks these browser APIs.
if (typeof window === "undefined") {
  globalThis.window = globalThis;
}
// Url.Current captures the location object when the bundle loads.
globalThis.location ??= {
  href: "", protocol: "", hostname: "", port: "",
  pathname: "", search: "", hash: "",
};
// An empty page. js_of_ocaml keeps `document` as it is when the test bundle
// loads, so it has to exist by then for tests to build views that attach
// listeners to it; a test that needs elements on the page puts them in.
if (typeof document === "undefined") {
  globalThis.addEventListener ??= () => {};
  globalThis.HTMLElement ??= class HTMLElement {};
  // js_of_ocaml also captures this constructor when loaded. FakePage
  // supplies the targets that change size in each layout pass.
  globalThis.ResizeObserver ??= class ResizeObserver {
    constructor(callback) { this.callback = callback; this.fresh = new WeakSet(); }
    observe(target) {
      const observers = (target.observers ??= new Set());
      if (!observers.has(this)) this.fresh.add(target);
      observers.add(this);
    }
    unobserve(target) { target.observers?.delete(this); }
    static deliver(targets) {
      const changes = new Map();
      for (const target of targets) {
        for (const observer of target.observers ?? []) {
          // A box of constant positive size reports only when observed afresh.
          if (target.constantSize && !observer.fresh.delete(target)) continue;
          if (!changes.has(observer)) changes.set(observer, []);
          changes.get(observer).push({target});
        }
      }
      for (const [observer, entries] of changes) observer.callback(entries, observer);
    }
  };
  globalThis.document = {
    documentElement: {constantSize: true, style: {setProperty: () => {}}},
    addEventListener: () => {},
    getElementById: () => null,
    querySelector: () => null,
    querySelectorAll: () => [],
    getElementsByClassName: () => [],
    activeElement: null,
  };
}
// The page's evaluation worker, which js_of_ocaml also looks up when the bundle
// loads. It says nothing unless a test answers for it (PlayedWorker).
globalThis.Worker ??= class Worker {
  postMessage(message) {
    globalThis.on_worker_request?.(this, message);
  }
  terminate() {}
};
// Captured at bundle load. The import test delivers the read result itself.
globalThis.FileReader ??= class FileReader { readAsText() {} };
if (typeof IDBKeyRange === "undefined") {
  globalThis.IDBKeyRange = {
    only: v => ({lower: v, upper: v}),
    bound: (lower, upper, openLower, openUpper) => ({lower, upper, openLower: !!openLower, openUpper: !!openUpper}),
    lowerBound: (lower, openLower) => ({lower, openLower: !!openLower}),
    upperBound: (upper, openUpper) => ({upper, openUpper: !!openUpper}),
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
