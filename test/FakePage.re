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

/* Node_helpers' keydown sets key and code to empty strings. Hazel
   reads KeyboardEvent.key, including a literal space for the space bar. */
let key_fields = (~ctrl=false, ~shift=false, ~prevent=() => (), key) => {
  let js = Js.Unsafe.inject;
  [
    ("key", js(Js.string(key))),
    ("code", js(Js.string(key))),
    ("shiftKey", js(Js.bool(shift))),
    ("ctrlKey", js(Js.bool(ctrl))),
    ("altKey", js(Js._false)),
    ("metaKey", js(Js._false)),
    ("preventDefault", js(Js.wrap_callback(prevent))),
    ("stopPropagation", js(Js.wrap_callback(() => ()))),
  ];
};
let keydown = (~ctrl=false, ~shift=false, node, key) =>
  Virtual_dom_test_helpers.Node_helpers.trigger(
    node,
    ~event_name="onkeydown",
    ~extra_fields=key_fields(~ctrl, ~shift, key),
  );

/* Node_helpers proxies object fields on each read. Dispatch on the
   mounted element when target and currentTarget must retain identity. */
let dispatch = (element, name, fields): unit => {
  let event =
    Js.Unsafe.obj(
      Array.of_list([
        ("type", Js.Unsafe.inject(Js.string(name))),
        ("bubbles", Js.Unsafe.inject(Js._true)),
        ...fields,
      ]),
    );
  Js.Unsafe.meth_call(
    element,
    "dispatchEvent",
    [|Js.Unsafe.inject(event)|],
  );
};

/* The browser moves focus on mousedown unless the control cancels it. */
let check_mousedown_keeps_focus = button => {
  let prevented = ref(false);
  Virtual_dom_test_helpers.Node_helpers.trigger(
    button,
    ~event_name="onmousedown",
    ~extra_fields=[
      (
        "preventDefault",
        Js.Unsafe.inject(Js.wrap_callback(() => prevented := true)),
      ),
    ],
  );
  Alcotest.check(
    Alcotest.bool,
    "mousedown preserves focus",
    true,
    prevented^,
  );
};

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

/* A 180x200 menu on a sample, given by its left, top, right and bottom, in a
   code box that clips, in a #main spanning 0..1000 by 0..800. */
let make_menu_page: Js.Unsafe.any =
  Js.Unsafe.eval_string(
    {|((left, top, right, bottom, boxBottom) => {
      const el = (parentNode, classes, [left, top, right, bottom], overflow) => {
        const set = new Set(classes);
        return Object.assign(new HTMLElement(), {parentNode, overflow, set,
          classList: {contains: c => set.has(c), add: c => set.add(c), remove: c => set.delete(c)},
          getClientRects: () => ({length: 1}),
          getBoundingClientRect: () => ({left, top, right, bottom})});
      };
      const main = el(null, [], [0, 0, 1000, 800], "auto");
      const box = el(main, [], [0, 0, 1000, boxBottom], "auto");
      const sample = el(box, ["sample"], [left, top, right, bottom], "visible");
      const menu = el(sample, ["sample-context-menu"], [0, 0, 180, 200], "visible");
      const data = {"anchor-class": "sample", "anchor-edge": "bottom",
        "local-top": "0", "local-left": "3", "flip": "true"};
      menu.getAttribute = n => data[n.replace("data-float-", "")] ?? null;
      menu.offsetWidth = 180; menu.offsetHeight = 200;
      menu.style = {setProperty: () => {}, visibility: "hidden", left: "0px", top: "0px"};
      return {main, menu, data};
    })|},
  );

/* HazelDOM installs hooks, including for typed input events. Run the
   callbacks with the same event object shared by their effects. */
let trigger_hazel = (node, ~event_name, ~extra_fields) => {
  let name = "hazel-event-" ++ String.drop_prefix(event_name, 2);
  let (_, handle) =
    Virtual_dom_test_helpers.Node_helpers.get_hook_value_opt(
      node,
      ~name,
      ~type_id=Haz3lcore.HazelDOM.listener_id,
    )
    |> Option.value_exn;
  let e = Js.Unsafe.obj(Array.of_list(extra_fields));
  Virtual_dom.Vdom.Effect.Expert.handle_js_of_ocaml(
    ~on_exn=raise,
    e,
    handle(e, ref(false)),
  );
};
let control_hazel = (node, extra, event_name, text) => {
  let target =
    Js.Unsafe.obj([|
      ("tagName", Js.Unsafe.inject(Js.string("INPUT"))),
      ("value", Js.Unsafe.inject(Js.string(text))),
    |]);
  trigger_hazel(
    node,
    ~event_name,
    ~extra_fields=[("target", Js.Unsafe.inject(target)), ...extra],
  );
};
