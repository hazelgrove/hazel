#!/usr/bin/env bash
# Inside one Steve build reservation and opam exec.
set -eu
source native-core-full/tools.sh
echo "Node $(node --version), OCaml $(ocamlopt -version), Dune $(dune --version)"
echo "JS $(js_of_ocaml --version), Wasm $(wasm_of_ocaml --version), $(wasm-opt --version)"
case "$1" in
  web)
    dune build @check
    dune build --profile release test/idb_stub.js test/haz3ltest.bc.js test/haz3ltest.bc.wasm.js
    ;;
  native)
    python3 native-core-full/native.py >"$TMPDIR/modules.txt"
    cd "$TMPDIR/native"
    dune build @check --profile release
    dune build test/cut.exe --profile release
    ;;
  *) exit 2 ;;
esac
