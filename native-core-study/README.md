# Scratch experiments for #2320

Run at the repository root on finish/native-core-study, based on e7f1fdc60b.
The extract uses line ranges at that revision. It generates stand-alone Dune
projects in $TMPDIR/slice and never builds Hazel's libraries. Nothing here
is linked into Hazel. The study and raw summaries are in the job's outbox.

Use a fresh TMPDIR. Create outbox and bin under it. The run used the
hazel-js-upgrade switch with OCaml 5.4.1, js_of_ocaml 6.5.0, re 1.14.0,
uuseg and uucp 18.0.0, Zarith 1.14 and Node 26.15.1. It also used the
6.5.0 wasm_of_ocaml binary already installed in hazel-wasm. build.sh
links that into the temporary bin if needed. Put wasm-merge, wasm-opt
and wasm-metadce from Binaryen version_134.a for x86_64 Linux there.

Check connectivity and the opam source checksums before unpacking. The two
additional packages were used as local source, with the top directory
stripped. They need no switch installation.

* [ecma-regex 0.1.0](https://github.com/YuriyKrasilnikov/ocaml-ecma-regex/archive/refs/tags/v0.1.0.tar.gz) under $TMPDIR/ecma
* [corvus-regex-ecma262 0.1.1](https://github.com/corvus-dotnet/corvus-regex-ecma262-ocaml/archive/refs/tags/v0.1.1.tar.gz) under $TMPDIR/corvus

Use the following in order with the local scheduler. The driver uses
STEVEDORE_THREADS simultaneous processes or defaults to six. Redirect
the logs to files. The depth experiments deliberately exceed the stack
in child processes with core dumps disabled.

```sh
export DUNE_CACHE=enabled XDG_CONFIG_HOME="$TMPDIR/config" npm_config_cache="$TMPDIR/npm"
mkdir -p "$TMPDIR/outbox"
steve build --cpu 9 --mem 6 -- opam exec --switch=hazel-js-upgrade -- bash native-core-study/measure.sh > "$TMPDIR/measure.log" 2>&1
steve build --cpu 6 --mem 2 -- opam exec --switch=hazel-js-upgrade -- python3 -B native-core-study/boundaries.py > "$TMPDIR/outbox/boundaries.txt" 2>&1
steve build --cpu 4 --mem 2 -- python3 native-core-study/impact.py > "$TMPDIR/outbox/overlap.txt"
```

The build runs @check before generating executables, a smoke check and
a small pilot. It also looks up cached JUnit results via quick.py. The
main run first compares each build with itself and then times three fresh
processes per target. Next data.py regenerates the large input set (seed
2320). run.py collects output and status per process. count.py aligns
cases in draw order, checks row and column counts and prints differences
relative to the JS build. Differences are observations, so counts.txt
and examples.txt are part of the result even when the exit code is zero.
Impact depends on the local set of origin/finish/* refs.

profile.py separately measures a pre-existing JS test bundle on this host.
It checks a specific Dune digest, size and unique entry point. The executable
has an older lexer. This is a historical estimate only. Use an installed
node_modules and a separate reservation for its single-process quick run.

```sh
steve build --cpu 1 --mem 24 -- python3 native-core-study/profile.py > "$TMPDIR/quick-profile.log" 2>&1
```

For a separate OS stack check I ran the following inside the verification
reservation after the build. The low OCaml stack check is in boundaries.py.

```sh
(ulimit -s 1024; ulimit -c 0; "$TMPDIR/slice/_build/default/native/main.exe" depth layers 200000)
```

The profile can be checked again with profile.py --reuse before discarding
the temporary project. This reads the saved V8 tree and starts no tests.
