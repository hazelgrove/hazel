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
  // js_of_ocaml also captures this constructor when loaded. FakePage
  // supplies the targets that change size in each layout pass.
  globalThis.ResizeObserver ??= class ResizeObserver {
    constructor(callback) { this.callback = callback; }
    observe(target) {
      const observers = (target.observers ??= new Set());
      // A root with a constant size reports only when observed afresh.
      if (target === document.documentElement && !observers.has(this)) this.fresh = true;
      observers.add(this);
    }
    unobserve(target) { target.observers?.delete(this); }
    static deliver(targets) {
      const changes = new Map();
      for (const target of targets) {
        for (const observer of target.observers ?? []) {
          if (target === document.documentElement) {
            if (!observer.fresh) continue;
            observer.fresh = false;
          }
          if (!changes.has(observer)) changes.set(observer, []);
          changes.get(observer).push({target});
        }
      }
      for (const [observer, entries] of changes) observer.callback(entries, observer);
    }
  };
  globalThis.document = {
    documentElement: {style: {setProperty: () => {}}},
    addEventListener: () => {},
    getElementById: () => null,
    querySelector: () => null,
    querySelectorAll: () => [],
    getElementsByClassName: () => [],
    activeElement: null,
    documentElement: {style: {setProperty: () => {}}},
  };
}
// The page's evaluation worker, which js_of_ocaml also looks up when the bundle
// loads. It says nothing unless a test answers for it (Test_UndoDuringRun).
globalThis.Worker ??= class Worker {
  postMessage(message) {
    globalThis.on_worker_request?.(this, message);
  }
  terminate() {}
};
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
