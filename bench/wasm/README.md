# Timing the evaluator worker

Build from the repository root with the [optional tools](../../INSTALL.md).

```sh
dune build --profile release src/web/www/worker.js @src/web/www/wasm-worker bench/wasm/browser.bc.js
```

Serve the repository root over HTTP locally. Open `bench/wasm/browser.html`
for JavaScript or `bench/wasm/browser.html?wasm` for WebAssembly. Use the
same browser and machine. The benchmark starts the requested worker directly
so a Wasm failure cannot silently give a JavaScript timing.

The first row shows five worker starts, in milliseconds from construction
until the handler announces its range. This includes local fetching and
compilation. The first start can have a cold cache. The last worker runs
each program once to warm up, then seven times with an empty evaluation
cache, checking the answer each time. The final row gives medians.

- `evalMs` is the evaluation time reported by WorkerServer across slices.
- `trip` starts just before posting the encoded request and ends on receipt
  of the final result, before the page decodes it.
- `withEncode` starts before encoding that same request. This includes the
  scan for integers too wide for Wasm. Parsing and statics run once outside
  both timers.

The first two programs are [eval-bench](../eval-bench.hz) and a recursive
Fibonacci function in a module. The remaining programs are lists with one
integer per line. This varies message size without changing nesting depth.

## Release measurements

Linux x86-64, Chromium 158.0.8127.88 and Firefox 161.0 headless, localhost.
Each row gives the median in milliseconds for base JS (`2dbe03999f`),
merged JS and merged Wasm. Three fresh profiles per variant gave 15 starts
and 21 measured evaluations. The three variants ran side by side on four
cores. The base had no Ready message, so its script posted a marker after
installing its handler. These measurements include contention. In particular,
Firefox Wasm's three eval-bench run medians were 1326, 816 and 831 ms.

| Measurement | Chromium base | JS | Wasm | Firefox base | JS | Wasm |
|---|---:|---:|---:|---:|---:|---:|
| Worker ready | 210.5 | 160.6 | 113.8 | 267 | 206 | 168 |
| eval-bench evaluation | 353.9 | 366.8 | 181.4 | 644 | 720 | 898 |
| Module evaluation | 191.4 | 191.5 | 90.1 | 340 | 340 | 447 |
| 100 lines | 3.2 | 3.0 | 1.2 | 5 | 5 | 5 |
| With page encoding | 4.1 | 3.5 | 1.9 | 7 | 7 | 7 |
| 1,000 lines | 27.5 | 25.9 | 11.6 | 47 | 47 | 35 |
| With page encoding | 38.4 | 35.0 | 23.4 | 61 | 63 | 51 |
| 4,000 lines | 117.6 | 118.1 | 48.4 | 246 | 255 | 157 |
| With page encoding | 153.5 | 158.4 | 103.2 | 332 | 350 | 250 |

The browser process tree's proportional set size (MiB) includes the page,
worker and browser overhead. These are medians of three snapshots at each
point. Collection and compilation can move them considerably.

| Snapshot | Chromium base | JS | Wasm | Firefox base | JS | Wasm |
|---|---:|---:|---:|---:|---:|---:|
| Before workers | 193 | 190 | 190 | 494 | 461 | 435 |
| After startup trials | 216 | 206 | 213 | 569 | 529 | 540 |
| After 4,000 lines | 537 | 487 | 449 | 715 | 749 | 749 |

## Function references in Firefox

[ref.wat](ref.wat) isolates the cost of taking a function reference in a
loop. Both loops store to the same mutable global. Only the source differs.
Assemble with `wasm-as ref.wat --all-features -o ref.wasm` and run in the
browser console in this directory.

```js
const {instance: {exports: f}} =
  await WebAssembly.instantiateStreaming(fetch("ref.wasm"));
for (let i = 0; i < 10; i++) {
  for (const key of (i % 2 ? ["cached", "direct"] : ["direct", "cached"])) {
    const start = performance.now();
    f[key](10000000);
    console.log(key, performance.now() - start);
  }
}
```

Dropping the first pair, median direct and cached times were 323 and 123 ms
in Firefox and 9.2 and 7.4 ms in Chromium. This isolates a cost, without
estimating how much of the evaluation time it accounts for. The worker uses
unmodified wasm_of_ocaml 6.5.0 and Binaryen 134.a.
