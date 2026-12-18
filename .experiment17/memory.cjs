const fs = require("node:fs")
globalThis.measureHeap17 = () => {
  global.gc()
  fs.writeSync(1, "HEAP17 " + process.memoryUsage().heapUsed + "\n")
  return 0
}
