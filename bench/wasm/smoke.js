// Run from the repository root. Adapt only the browser's worker API.
// In particular, wait for wasm_of_ocaml to install its message handler.
const { isMainThread, Worker, parentPort } = require("node:worker_threads");

if (isMainThread) {
  const client = require("../../_build/default/bench/wasm/smoke.bc.js");
  const worker = new Worker(__filename);
  let ready = false;
  const deadline = setTimeout(() => { throw Error("No worker result"); }, 30000);
  worker.on("message", (message) => {
    if (!ready) {
      ready = true;
      worker.postMessage(client.request(message));
    } else if (client.check(message)) {
      clearTimeout(deadline);
      console.log("Wasm worker evaluated 6 * 7 and M.inc(41) to 42, capturing x = 41");
      worker.terminate();
    }
  });
} else {
  globalThis.postMessage = message => parentPort.postMessage(message);
  Object.defineProperty(globalThis, "onmessage", {
    get: () => null,
    set(handler) {
      parentPort.on("message", data => handler({ data }));
    },
  });
  require("../../_build/default/src/web/www/worker.bc.wasm.js");
}
