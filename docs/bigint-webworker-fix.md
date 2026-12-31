# BigInt WebWorker Serialization Fix

> **Status: no longer needed.** Since the move to Jane Street's v0.18 preview
> packages and js_of_ocaml 6 (#1131, #2838), opam installs a `zarith_stubs_js`
> whose `runtime.js` already uses native BigInt (and ships a `runtime.wat` for
> wasm_of_ocaml). The vendored file and the `setup-zarith` Makefile target and CI
> step have been removed. The rest of this document is kept as background.

This document explains the vendored zarith runtime and why it was needed.

**Vendored file:** `vendor/zarith_native_bigint_runtime.js`
**Source:** `zarith_stubs_js` v0.17.0
**Purpose:** Fixes BigInt serialization through WebWorker `postMessage`

### The Problem

Hazel uses a WebWorker for evaluation to avoid blocking the UI. Data (including
the AST with BigInt values) is sent to/from the worker via `postMessage`, which
uses the browser's [structured clone algorithm](https://developer.mozilla.org/en-US/docs/Web/API/Web_Workers_API/Structured_clone_algorithm).

The `zarith_stubs_js` package (v0.16.x) that provides BigInt support for
js_of_ocaml uses the [BigInteger.js](https://github.com/peterolson/BigInteger.js)
library internally. BigInteger.js creates custom JavaScript objects with
prototype methods like `.lt()`, `.add()`, etc. When these objects pass through
structured clone, **the prototype chain is lost** - the data survives but the
methods don't. This caused crashes when displaying evaluation results containing
large integers.

### The Solution

Starting in v0.17.0, `zarith_stubs_js` switched to using **native JavaScript
`BigInt`** instead of BigInteger.js. Native `BigInt` is a primitive type that
fully survives structured clone.

However, we cannot simply upgrade to zarith_stubs_js v0.17.0 because it requires
upgrading the Jane Street packages. At the time of this fix (January 2026),
bonsai v0.17.0 on opam constrains `js_of_ocaml < 5.7.0`, and versions of
`js_of_ocaml-compiler` before 5.7.0 require `ocaml < 5.2`. Note that bonsai's
master branch on GitHub has updated to require `js_of_ocaml >= 6.0.0`, so a
future bonsai release should resolve this constraint issue.

### Our Approach

We vendor the `runtime.js` from zarith_stubs_js v0.17.0 and copy it into the
opam switch at build time, replacing the v0.16.x version. This gives us native
BigInt support without upgrading the package.

The `Makefile` has a `setup-zarith` target that performs this copy:

```makefile
setup-zarith:
    cp vendor/zarith_native_bigint_runtime.js "$${OPAM_SWITCH_PREFIX:-$$(opam var prefix)}/lib/zarith_stubs_js/runtime.js"
```

This target is automatically run before builds (`make dev`, `make release`, etc.)
and in CI.

### Alternatives Considered

1. **Full package upgrade** - Blocked by OCaml version / js_of_ocaml constraints
   as described above.

2. **O(n) serialization shim** - Our previous approach: recursively walk the
   entire message payload before/after `postMessage`, converting BigInts to
   tagged strings (`{__hazel_bigint__: "123"}`) and back. This worked but added
   overhead proportional to message size (4 traversals per worker round-trip).

### Future Considerations

- **When a new bonsai release is published to opam** (with the js_of_ocaml >= 6.0.0
  constraint from master), we should be able to remove this vendored file and do
  a proper upgrade. At that point:
  1. Upgrade zarith_stubs_js to v0.17.0+ via opam
  2. Remove `vendor/zarith_native_bigint_runtime.js`
  3. Remove the `setup-zarith` target from the Makefile
  4. Remove the `setup-zarith` dependencies from other Makefile targets

- **If zarith_stubs_js changes its internal representation again**, we may need
  to update the vendored file. Check the [zarith_stubs_js releases](https://github.com/janestreet/zarith_stubs_js)
  for changes.

- **The vendored runtime.js API is stable** - it implements the same `ml_z_*`
  functions as the original, just with native BigInt instead of BigInteger.js.
  There should be no compatibility issues.

### Related Files

- `vendor/zarith_native_bigint_runtime.js` - The vendored runtime file
- `src/web/util/WorkerClient.re` - Client-side worker communication
- `src/web/util/WorkerServer.re` - Worker-side message handling
- `Makefile` - `setup-zarith` target
- `.github/actions/setup-hazel-toolchain/action.yml` - CI setup-zarith step
