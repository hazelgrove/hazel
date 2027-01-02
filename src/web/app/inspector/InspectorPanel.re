/* Matthew Hammer's inspector above the bar (#2676 and #2698). A single
   grid row takes space from the editor, so it cannot cover the cursor. */
open Virtual_dom.Vdom;
open Util;
open Js_of_ocaml;
let details_open = ref(false);
let panel_height: ref(option(int)) = ref(None);
let listeners: ref(list(Dom_html.event_listener_id)) = ref([]);
let stop = () => {
  List.iter(listeners^, ~f=Dom_html.removeEventListener);
  listeners := [];
};
let after_draw = f => {
  let frame = f =>
    Dom_html.window##requestAnimationFrame(Js.wrap_callback(_ => f()))
    |> ignore;
  frame(() => frame(f));
};
let close = () => {
  stop();
  panel_height := None;
  details_open := false;
  after_draw(JsUtil.focus_active_editor);
};
let change = (~globals: Globals.t, context) => {
  let showing = globals.settings.context_inspector;
  let opened = context ? showing : details_open^;
  if (opened) {
    close();
  } else {
    details_open := !context;
    after_draw(JsUtil.scroll_cursor_into_view_if_needed);
  };
  globals.inject_global(context || showing ? Set(ContextInspector) : Redraw);
};

let button = (~name, ~on_escape=?, ~attrs=[], ~click, children) =>
  Node.button(
    ~attrs=[
      Attr.create("type", "button"),
      Attr.create("aria-label", name),
      Attr.title(name),
      Attr.on_click(_ => Effect.Many([Effect.Stop_propagation, click()])),
      Attr.on_keydown_js_of_ocaml(evt =>
        switch (Key.mk(KeyDown, evt).key) {
        | D("Escape") =>
          Option.value_map(on_escape, ~default=Effect.Ignore, ~f=f => f(evt))
        | D("Tab") => Effect.Ignore
        | _ => Effect.Stop_propagation
        }
      ),
      ...attrs,
    ],
    children,
  );

let toggle = (~globals: Globals.t, context) => {
  let opened = context ? globals.settings.context_inspector : details_open^;
  let name = context ? "Context" : "Cursor details";
  let id = context ? "context-toggle" : "details-toggle";
  let classes =
    context ? ["gamma"] @ (opened ? ["visible"] : []) : ["details-toggle"];
  button(
    ~name,
    ~on_escape=
      evt =>
        if (opened) {
          Dom.preventDefault(evt);
          Effect.Many([Effect.Stop_propagation, change(~globals, context)]);
        } else {
          Effect.Ignore;
        },
    ~attrs=[
      Attr.id(id),
      Attr.classes(classes),
      Attr.create("aria-expanded", Bool.to_string(opened)),
      Attr.create("aria-controls", "ci-expanded"),
    ],
    ~click=() => change(~globals, context),
    context ? [Icons.gamma] : [],
  );
};
let context_toggle = (~globals) => toggle(~globals, true);
let details_toggle = (~globals) => toggle(~globals, false);

let window_size = (field, default) =>
  Js.Optdef.get(Js.Unsafe.get(Dom_html.window, field), _ => default);
let height = () => window_size("innerHeight", 800);
let limit = () => max(80, height() - 185);
let clamp = n => max(80, min(n, limit()));
let pixels = () =>
  clamp(Option.value(panel_height^, ~default=height() * 2 / 5));
let css_height = h => Int.to_string(h) ++ "px";

/* The document holds the drag across redraws. End it on blur as well
   as mouseup, and on closing either panel. */
let resize_grip = (~globals: Globals.t) => {
  let resize = h => {
    panel_height := Some(clamp(h));
    Option.iter(
      JsUtil.get_elem_by_id_opt("ci-expanded"),
      ~f=el => {
        el##.style##.maxHeight := Js.string("");
        el##.style##.height := Js.string(css_height(pixels()));
      },
    );
  };
  let redraw = () => {
    after_draw(JsUtil.scroll_cursor_into_view_if_needed);
    globals.inject_global(Redraw);
  };
  let start = evt =>
    if (evt##.button != 0) {
      Effect.Ignore;
    } else {
      stop();
      let bottom =
        Option.value_map(
          JsUtil.get_elem_by_id_opt("ci-expanded"),
          ~default=height() - 30,
          ~f=el =>
          Int.of_float(Js.to_float(el##getBoundingClientRect##.bottom))
        );
      let move = (e: Js.t(Dom_html.mouseEvent)) => {
        resize(bottom - Int.of_float(Js.to_float(e##.clientY)));
        Js._true;
      };
      let finish = _ => {
        stop();
        Effect.Expert.handle_non_dom_event_exn(redraw());
        Js._true;
      };
      listeners :=
        [
          Dom_html.addEventListener(
            Dom_html.document,
            Dom_html.Event.mousemove,
            Dom_html.handler(move),
            Js._false,
          ),
          Dom_html.addEventListener(
            Dom_html.document,
            Dom_html.Event.mouseup,
            Dom_html.handler(finish),
            Js._false,
          ),
          Dom_html.addEventListener(
            Dom_html.window,
            Dom_html.Event.blur,
            Dom_html.handler(finish),
            Js._false,
          ),
        ];
      Dom.preventDefault(evt);
      Effect.Stop_propagation;
    };
  let key = evt =>
    switch (Key.mk(KeyDown, evt).key) {
    | D(("ArrowUp" | "ArrowDown") as arrow) =>
      Dom.preventDefault(evt);
      let current =
        Option.value_map(
          JsUtil.get_elem_by_id_opt("ci-expanded"), ~default=pixels(), ~f=el =>
          el##.offsetHeight
        );
      resize(current + (String.equal(arrow, "ArrowUp") ? 24 : (-24)));
      Effect.Many([Effect.Stop_propagation, redraw()]);
    | _ => Effect.Ignore
    };
  Node.div(
    ~attrs=[
      Attr.class_("ci-expanded-grip"),
      Attr.create("role", "separator"),
      Attr.tabindex(0),
      Attr.title("Drag or use Up and Down to resize"),
      Attr.create("aria-label", "Inspector height"),
      Attr.create("aria-orientation", "horizontal"),
      Attr.create("aria-valuenow", Int.to_string(pixels())),
      Attr.create("aria-valuemin", "80"),
      Attr.create("aria-valuemax", Int.to_string(limit())),
      Attr.on_mousedown_js_of_ocaml(start),
      Attr.on_keydown_js_of_ocaml(key),
    ],
    [],
  );
};

let view = (~globals: Globals.t, ~details, ~context) => {
  let showing = globals.settings.context_inspector;
  if (!globals.settings.core.statics || ! details_open^ && !showing) {
    stop();
    Node.none;
  } else {
    let close = () => change(~globals, showing);
    let metrics = globals.live.font_metrics;
    let width =
      max(
        15,
        Int.of_float(
          Float.of_int(window_size("innerWidth", 1024) - 80)
          /. Float.max(metrics.col_width, 1.),
        ),
      );
    let rows =
      max(
        4,
        Int.of_float(
          Float.of_int(pixels() - 45) /. Float.max(metrics.row_height, 1.),
        ),
      );
    let title = showing ? "Context" : "Cursor details";
    let body = showing ? [context(~width, ~rows)] : details(~width, ~rows);
    let key = evt =>
      switch (Key.mk(KeyDown, evt).key) {
      | D("Escape") =>
        Dom.preventDefault(evt);
        Effect.Many([Effect.Stop_propagation, close()]);
      | _ => Effect.Stop_propagation
      };
    Node.div(
      ~attrs=[
        Attr.id("ci-expanded"),
        Attr.create("role", "region"),
        Attr.create("aria-label", title),
        Attr.create(
          "style",
          (Option.is_none(panel_height^) ? "max-height:" : "height:")
          ++ css_height(pixels()),
        ),
        Attr.on_keydown_js_of_ocaml(key),
      ],
      [
        resize_grip(~globals),
        Node.div(
          ~attrs=[Attr.class_("inspector-heading")],
          [
            Node.text(title),
            button(~name="Close inspector", ~click=close, [Node.text("×")]),
          ],
        ),
        Node.div(
          ~attrs=[Attr.class_("ci-expanded-body"), Attr.tabindex(0)],
          body,
        ),
      ],
    );
  };
};
