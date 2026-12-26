/* What runs this program. Whoever does something else on one of them matches on
   it without a wildcard, so that nothing is switched off on a new one unseen. */
type t =
  | JavaScript
  | Wasm
  /* and OCaml's bytecode: no JavaScript around */
  | Native;

/* An engine without a name here is an error at the start. */
let current: t;
