open Js_of_ocaml;
/* Return the frame request callback and the function that detaches observers. */
let watch:
  (Js.t(Dom_html.element), Js.Unsafe.any) => (Js.Unsafe.any, unit => unit);
