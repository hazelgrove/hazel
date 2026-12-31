# Source inside steve build, after opam exec --switch=hazel-js-upgrade --.
# Add only the Wasm commands and library, never the other switch's OS/OCaml libraries.
tools="${WASM_SWITCH:-$HOME/.opam/hazel-jsoo6}"
mkdir -p "$TMPDIR/bin" "$TMPDIR/lib"
for name in wasm_of_ocaml wasm-merge wasm-opt wasm-metadce; do
  if ! command -v "$name" >/dev/null && [ ! -e "$TMPDIR/bin/$name" ]; then
    ln -s "$tools/bin/$name" "$TMPDIR/bin/"
  fi
done
if [ ! -e "$TMPDIR/lib/wasm_of_ocaml-compiler" ]; then
  ln -s "$tools/lib/wasm_of_ocaml-compiler" "$TMPDIR/lib/"
fi
export PATH="$TMPDIR/bin:$PATH" OCAMLPATH="$TMPDIR/lib${OCAMLPATH:+:$OCAMLPATH}"
