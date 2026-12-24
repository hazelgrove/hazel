let impl: lazy_t(Js_of_ocaml.Js.Unsafe.any);
let same: ('a, 'a) => bool;
let js_hash: unit => Js_of_ocaml.Js.Unsafe.any;
module Pairs: {
  type t = Js_of_ocaml.Js.Unsafe.any;
  let create: unit => t;
  let find_impl: lazy_t(t);
  let add_impl: lazy_t(t);
  let find: (t, 'a, 'a) => option(bool);
  let add: (t, 'a, 'a, bool) => unit;
};
