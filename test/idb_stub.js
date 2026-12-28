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
  globalThis.document = {
    documentElement: {style: {setProperty: () => {}}},
    addEventListener: () => {},
    getElementById: () => null,
    querySelector: () => null,
    querySelectorAll: () => [],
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
