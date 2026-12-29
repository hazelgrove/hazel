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

/* A client may fail without aborting the rest of the browser's pass.
   In a test, account for every failure, including those during cleanup. */
let layout = (~resized=[], ~errors=[], ()): unit => {
  let root = Js.Unsafe.get(document(), "documentElement");
  let reports = ref([]);
  let record = msg => reports := [Js.to_string(msg), ...reports^];
  with_props(
    Js.Unsafe.get(window, "console"),
    [("error", Js.Unsafe.inject(Js.wrap_callback(record)))],
    (): unit =>
    Js.Unsafe.meth_call(
      Js.Unsafe.get(window, "ResizeObserver"),
      "deliver",
      [|Js.Unsafe.inject(Js.array(Array.of_list([root, ...resized])))|],
    )
  );
  let seen = List.rev(reports^);
  let matches = (substring, msg) => String.is_substring(msg, ~substring);
  if (!List.equal(matches, errors, seen)) {
    Alcotest.check(
      Alcotest.list(Alcotest.string),
      "layout errors",
      errors,
      seen,
    );
  };
};
