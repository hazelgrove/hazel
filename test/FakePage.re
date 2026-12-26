/* For tests that need something on the page: idb_stub.js gives them an empty
   one, whose document and window these fill in for the length of a test. */
module Js = Js_of_ocaml.Js;

/* Run [f] with properties of a global object replaced. */
let with_props =
    (obj: Js.Unsafe.any, props: list((string, Js.Unsafe.any)), f) => {
  let old =
    List.map(props, ~f=((k, _)) => (k, Js.Unsafe.get(obj, Js.string(k))));
  let set = List.iter(~f=((k, v)) => Js.Unsafe.set(obj, Js.string(k), v));
  set(props);
  Exn.protect(~f, ~finally=() => set(old));
};
let document = (): Js.Unsafe.any =>
  Js.Unsafe.inject(Js_of_ocaml.Dom_html.document);
let window: Js.Unsafe.any = Js.Unsafe.inject(Js.Unsafe.global);

/* Drive the observer after rendering the test page, before paint. */
let layout = (~resized=[], ()): unit => {
  let root = Js.Unsafe.get(document(), "documentElement");
  Js.Unsafe.meth_call(
    Js.Unsafe.get(window, "ResizeObserver"),
    "deliver",
    [|Js.Unsafe.inject(Js.array(Array.of_list([root, ...resized])))|],
  );
};
