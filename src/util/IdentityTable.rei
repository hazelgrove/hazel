type t('k, 'v) = Js_of_ocaml.Js.Unsafe.any;
let create: unit => Js_of_ocaml.Js.Unsafe.any;
let find_opt: (Js_of_ocaml.Js.Unsafe.any, 'k) => option('v);
let replace: (Js_of_ocaml.Js.Unsafe.any, 'k, 'v) => unit;
