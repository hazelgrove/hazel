/* Reads layout after the browser computes it and before it paints, so the
   reads force no layout of their own. */

type write = unit => unit;
type read = unit => write;

/* Runs a read after the next layout, then its write once every read of that
   frame has run. Call from outside a read or write. */
let schedule: read => unit;

/* Registers a callback for elements whose size changed; `watch` attaches an
   element to it. */
let watcher:
  (list(Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)) => write) => int;
let watch: (int, Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element)) => unit;
let unwatch: Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.element) => unit;
