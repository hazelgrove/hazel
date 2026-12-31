/* OnSurface carries a value, never a callback or a DOM object. The value
   travels directly to the nearest SurfaceScope's compiled responder.
   This gives native listeners the same transaction and slots as a frame. */
open Virtual_dom.Vdom;
open Js_of_ocaml;

type receiver = {
  instance: Js.Unsafe.any,
  respond: Js.Unsafe.any,
};
type scope = {
  mutable root: option(Js.t(Dom_html.element)),
  mutable active: option(receiver),
};
let create = () => {
  root: None,
  active: None,
};

module Boundary =
  Attr.Hooks.Make_js_of_ocaml({
    module Input = {
      type t = scope;
      let sexp_of_t = _ => Sexp.Atom("surface-scope");
      let combine = (_, latest) => latest;
    };
    module State = {
      type t = unit;
    };
    let init = (s: scope, el) => s.root = Some(el);
    let on_mount = `Do_nothing;
    let update = (~old_input: scope, ~new_input: scope, (), el) => {
      old_input.root = None;
      new_input.root = Some(el);
    };
    let destroy = (s: scope, (), _) => s.root = None;
  });
let boundary = s => Attr.create_hook("surface-scope", Boundary.create(s));

/* Virtual_dom provides pointerenter but not the bubbling pointerover,
   and a normal pointerdown would miss presses consumed by child controls. */
module PointerHook = {
  module Input = {
    type t = {
      name: string,
      capture: bool,
      run: Js.Unsafe.any => unit,
    };
    let sexp_of_t = (v: t) => Sexp.Atom(v.name);
    let combine = (_, latest) => latest;
  };
  module State = {
    type t = (ref(Input.t), Dom_html.event_listener_id);
  };
  let init = (input: Input.t, el) => {
    let current = ref(input);
    let id =
      Dom_html.addEventListenerWithOptions(
        el,
        Dom_html.Event.make(input.name),
        ~capture=Js.bool(input.capture),
        Dom_html.handler((event: Js.t(Dom_html.event)) => {
          current^.run(Js.Unsafe.inject(event));
          Js._true;
        }),
      );
    (current, id);
  };
  let on_mount = `Do_nothing;
  let update = (~old_input as _, ~new_input, (current, _), _) =>
    current := new_input;
  let destroy = (_, (_, id), _) => Dom_html.removeEventListener(id);
};
module Pointer = Attr.Hooks.Make_js_of_ocaml(PointerHook);

let js = Js.Unsafe.inject;
let str = s => js(Js.string(s));
let obj = fields => js(Js.Unsafe.obj(fields));
let method_ = (el, name, args): Js.Unsafe.any =>
  Js.Unsafe.meth_call(el, name, args);
let flag = (v, k) => Js.to_bool(Js.Unsafe.get(v, k));
let contains = (root, node) =>
  Js.to_bool(Js.Unsafe.meth_call(root, "contains", [|js(node)|]));

/* Only a trusted click can change fullscreen. The grant cannot affect
   another panel, even if the browser has moved focus in the meantime. */
let toggle = (root, e) => {
  let doc = Dom_html.document;
  let active = Js.Unsafe.get(doc, "fullscreenElement");
  let activation =
    Js.Unsafe.get(Dom_html.window##.navigator, "userActivation");
  if (flag(e, "isTrusted")
      && Js.Optdef.test(activation)
      && flag(activation, "isActive")) {
    let attempt = promise =>
      ignore(method_(promise, "catch", [|js(Js.wrap_callback(_ => ()))|]));
    if (Js.Unsafe.equals(active, Js.null)) {
      attempt(method_(root, "requestFullscreen", [||]));
    } else if (Js.Unsafe.equals(active, root)) {
      attempt(method_(doc, "exitFullscreen", [||]));
    };
  };
};

/* The Event grant exists only during this callback. Focus can synchronously
   fire another event, so restore the previous grant on return. */
let grant = (root: Js.t(Dom_html.element), name, e) => {
  let action = f => js(Js.wrap_callback(f));
  let delegate = key => action(() => ignore(method_(e, key, [||])));
  let focus = () =>
    Js.Opt.iter(root##querySelector(Js.string("[data-receive-focus]")), el =>
      ignore(
        method_(
          el,
          "focus",
          [|obj([|("preventScroll", js(Js._true))|])|],
        ),
      )
    );
  let target =
    obj([|
      ("preventDefault", delegate("preventDefault")),
      ("stopPropagation", delegate("stopPropagation")),
      ("stopImmediatePropagation", delegate("stopImmediatePropagation")),
      ("focus", action(focus)),
      ("toggleFullscreen", action(() => toggle(root, e))),
    |]);
  let unit = js(Js.array([||]));
  let methods =
    Js.Unsafe.obj([|
      ("preventDefault", unit),
      ("stopPropagation", unit),
      ("stopImmediatePropagation", unit),
      ("focus", unit),
    |]);
  if (String.equal(name, "fullscreen")) {
    Js.Unsafe.set(methods, "toggleFullscreen", unit);
  };
  obj([|("target", target), ("methods", js(methods))|]);
};

let payload = (root, receiver: receiver, name, route, e) => {
  let field = (key, fallback) =>
    Js.Optdef.get(Js.Unsafe.get(e, key), () => fallback);
  let bool = key => field(key, js(Js._false));
  let number = key => field(key, js(0));
  let text = key => field(key, str(""));
  let target: Js.t(Dom_html.element) = Js.Unsafe.get(e, "target");
  let value =
    switch (name) {
    | "click"
    | "pointerover"
    | "keydown" =>
      Js.Opt.bind(target##closest(Js.string("[data-value]")), el =>
        contains(root, el)
          ? el##getAttribute(Js.string("data-value")) : Js.null
      )
    | _ => Js.null
    };
  let related = field("relatedTarget", js(Js.null));
  let inside = String.equal(name, "focusout") && contains(root, related);
  let contact =
    obj([|
      ("pointer", number("pointerId")),
      ("x", number("clientX")),
      ("y", number("clientY")),
    |]);
  /* Native sampling can be expensive. Finish it before starting the
     time-limited transaction, and only on an explicitly requested press. */
  let samples =
    if (String.equal(name, "sample")) {
      let hit = method_(receiver.instance, "sample", [|contact|]);
      obj([|("h", hit), ("t", js(Js.null))|]);
    } else {
      js(Js.null);
    };
  let modifiers =
    obj([|
      ("ctrl", bool("ctrlKey")),
      ("alt", bool("altKey")),
      ("shift", bool("shiftKey")),
      ("meta", bool("metaKey")),
    |]);
  let fields =
    obj([|
      ("action", route),
      ("value", js(Js.Opt.get(value, () => Js.string("")))),
      ("key", text("key")),
      ("repeated", bool("repeat")),
      ("inside", js(Js.bool(inside))),
      ("contact", contact),
      ("primary", bool("isPrimary")),
      ("button", number("button")),
      ("buttons", number("buttons")),
      ("device", text("pointerType")),
      ("samples", samples),
      ("modifiers", modifiers),
    |]);
  obj([|("c", str("Input")), ("v", fields)|]);
};

let attr = (scope: scope, name, route) => {
  let run = e =>
    switch (scope.root, scope.active) {
    | (Some(root), Some(receiver)) when flag(root, "isConnected") =>
      let focused = () =>
        Js.Opt.case(
          Dom_html.document##.activeElement,
          () => false,
          el => contains(root, el),
        );
      let allowed =
        switch (name) {
        | "window-keydown"
        | "window-keyup" => focused()
        | "window-blur" => true
        | _ => contains(root, Js.Unsafe.get(e, "target"))
        };
      if (allowed) {
        try({
          let input = payload(root, receiver, name, route, e);
          let bindings = method_(receiver.instance, "bindings", [||]);
          let previous: Js.Unsafe.any = Js.Unsafe.get(bindings, "Event");
          Js.Unsafe.set(bindings, "Event", grant(root, name, e));
          Exn.protect(
            ~finally=() => Js.Unsafe.set(bindings, "Event", previous),
            ~f=
              () => ignore(Js.Unsafe.fun_call(receiver.respond, [|input|])),
          );
        }) {
        | exn => prerr_endline("Surface event: " ++ Exn.to_string(exn))
        };
      };
    | _ => ()
    };
  let fire = evt => {
    run(js(evt));
    Effect.Ignore;
  };
  let pointer = (event, capture) =>
    Attr.create_hook(
      "surface-" ++ name,
      Pointer.create({
        name: event,
        capture,
        run,
      }),
    );
  switch (name) {
  | "sample"
  | "pointerdown" => Attr.on_pointerdown_js_of_ocaml(fire)
  | "pointermove" => Attr.on_pointermove_js_of_ocaml(fire)
  | "pointerup" => Attr.on_pointerup_js_of_ocaml(fire)
  | "pointercancel" => Attr.on_pointercancel_js_of_ocaml(fire)
  | "pointerleave" => Attr.on_pointerleave_js_of_ocaml(fire)
  | "pointerover" => pointer("pointerover", false)
  | "capture-pointerdown" => pointer("pointerdown", true)
  | "click"
  | "fullscreen" => Attr.on_click_js_of_ocaml(fire)
  | "keydown" => Attr.on_keydown_js_of_ocaml(fire)
  | "focusout" => Attr.on_focusout_js_of_ocaml(fire)
  | "mousedown" => Attr.on_mousedown_js_of_ocaml(fire)
  | "wheel" => Attr.on_wheel_js_of_ocaml(fire)
  | "contextmenu" => Attr.on_contextmenu_js_of_ocaml(fire)
  | "window-keydown" =>
    Attr.Global_listeners.keydown_js_of_ocaml(~phase=Capture, ~f=fire)
  | "window-keyup" =>
    Attr.Global_listeners.keyup_js_of_ocaml(~phase=Capture, ~f=fire)
  | "window-blur" =>
    Attr.Global_listeners.blur_js_of_ocaml(~phase=Bubbling, ~f=fire)
  | _ => Attr.empty
  };
};
