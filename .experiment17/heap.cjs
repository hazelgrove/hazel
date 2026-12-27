globalThis.sampleHeap = step => {
    globalThis.gc()
    globalThis.gc()
    console.log('POST_GC', step, process.memoryUsage().heapUsed)
}
