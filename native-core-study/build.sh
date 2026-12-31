#!/usr/bin/env bash
set -eu
python3 native-core-study/prepare.py
if [ ! -s "$TMPDIR/quick2.log" ]; then
  python3 native-core-study/quick.py > "$TMPDIR/quick2.log" 2> "$TMPDIR/quick.err" &
  reader=$!
  trap 'wait "$reader" || true' EXIT
fi
cd "$TMPDIR/slice"
export PATH="$TMPDIR/bin:$PATH"
# Use the installed 6.5.0 Wasm compiler with the same switch as the JS build.
if ! command -v wasm_of_ocaml >/dev/null; then
  if [ ! -e "$TMPDIR/bin/wasm_of_ocaml" ]; then
    ln -s "$HOME/.opam/hazel-wasm/bin/wasm_of_ocaml" "$TMPDIR/bin/"
  fi
fi
dune build @check --profile release
dune build --profile release native/main.exe js/main.bc.js wasm/main.bc.wasm.js
cd - >/dev/null
python3 native-core-study/data.py 10
python3 native-core-study/run.py smoke > "$TMPDIR/smoke.log" 2>&1
python3 native-core-study/run.py compare > "$TMPDIR/pilot.log" 2>&1
python3 native-core-study/count.py > "$TMPDIR/pilot-counts.log"
