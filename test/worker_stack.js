// The page and worker bundles each install a js_of_ocaml runtime. Give
// them separate globals and pass only the flat Marshal messages between.
globalThis.runWorker = requests => {
  const replies = [], slices = [];
  const worker = {
    console, performance, crypto, TextDecoder, TextEncoder, setTimeout, clearTimeout,
    onmessage: null,
    postMessage: reply => replies.push(reply),
    MessageChannel: class {
      port1 = {};
      port2 = { postMessage: data => slices.push(() => this.port1.onmessage({ data })) };
    },
  };
  worker.self = worker;
  const filename = process.argv[2];
  const code = require("node:fs").readFileSync(filename, "utf8");
  require("node:vm").runInNewContext(code, worker, { filename });
  for (const data of requests) worker.onmessage({ data });
  while (slices.length) slices.shift()();
  return replies;
};
