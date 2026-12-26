type t =
  | JavaScript
  | Wasm
  | Native;

let current =
  switch (Stdlib.Sys.backend_type) {
  | Other("js_of_ocaml") => JavaScript
  | Other("wasm_of_ocaml") => Wasm
  | Native
  | Bytecode => Native
  | Other(name) => failwith("Engine: unknown engine " ++ name)
  };
