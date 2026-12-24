/* The type probe's mode glyph (⇐ ⇒ ⇓ ↔) as rendered: a click on it cycles the
   reading and stops click and dblclick propagation at the glyph; pointerdown
   still reaches the projector wrapper, moving the caret onto the probe. */

open Alcotest;
open Language;
open Test_Statics_Prelude;
module H = Virtual_dom_test_helpers.Node_helpers;
module Probe = Haz3lcore.ProjectorBase.Cook(Haz3lcore.TypeProj.M);

/* Render the probe over `let x : Int = 1 in x` (whose `1` has an expected
   type) and return its mode glyph element and recorded local actions. */
let render_glyph = (): (H.t, ref(list(string))) => {
  let map = statics(parse_exp("let x : Int = 1 in x"));
  let one =
    info_where(
      map,
      fun
      | Atom(Int(_)) => true
      /* Only an integer literal matches `1`; every other expression form,
         present or future, is not an integer literal. */
      | _ => false,
    );
  let sent = ref([]);
  let info: Haz3lcore.ProjectorBase.info = {
    id: Info.id_of(InfoExp(one)),
    syntax: [],
    statics: Some(InfoExp(one)),
    dynamics: None,
    elaborated: None,
    utility: Haz3lcore.ProjectorInfo.utility,
  };
  let view =
    Probe.view({
      model: Option.value_exn(Probe.init(Exp(one.user_term))),
      info,
      local: a => {
        sent := [a, ...sent^];
        Ui_effect.Ignore;
      },
      parent: _ => Ui_effect.Ignore,
      view_seg:
        (
          ~background as _bg=?,
          ~classes as _cl=?,
          ~text_only as _tx=?,
          ~bare as _bare=?,
          _sort,
          _seg,
        ) => Virtual_dom.Vdom.Node.none,
      status: {
        kind: Statics,
        sort: Exp,
        editor_active: true,
        indication: None,
        selected: false,
        error: false,
        warning: false,
      },
      core_settings: CoreSettings.on,
    });
  let offside = Option.value_exn(view.offside) |> H.unsafe_convert_exn;
  (H.select_first_exn(offside, ~selector=".mode"), sent);
};

let click_glyph = (~double=false, ()): (list(string), bool) => {
  let (glyph, sent) = render_glyph();
  let stopped = ref(false);
  let fields = [
    (
      "stopPropagation",
      Js_of_ocaml.Js.Unsafe.inject(
        Js_of_ocaml.Js.wrap_callback(() => stopped := true),
      ),
    ),
  ];
  if (double) {
    H.trigger(glyph, ~event_name="ondblclick", ~extra_fields=fields);
  } else {
    H.User_actions.click_on(glyph, ~extra_event_fields=fields);
  };
  (sent^, stopped^);
};

let attribute = (node: H.t, name: string): option(string) =>
  switch (node) {
  | Element({ attributes, _ }) =>
    List.Assoc.find(attributes, ~equal=String.equal, name)
  | Text(_)
  | Widget => None
  };

let has_handler = (node: H.t, name: string): bool =>
  switch (node) {
  | Element({ handlers, _ }) =>
    List.Assoc.mem(handlers, ~equal=String.equal, name)
  | Text(_)
  | Widget => false
  };

let tests = (
  "TypeProjToggle",
  [
    test_case(
      "a click on the mode glyph toggles the reading",
      `Quick,
      () => {
        let (sent, stopped) = click_glyph();
        check(list(string), "actions sent", ["ToggleDisplay"], sent);
        check(bool, "click stops at the glyph", true, stopped);
      },
    ),
    test_case(
      "a double-click on the mode glyph does not reach the offside toggle",
      `Quick,
      () => {
        let (sent, stopped) = click_glyph(~double=true, ());
        check(list(string), "actions sent", [], sent);
        check(bool, "dblclick stops at the glyph", true, stopped);
      },
    ),
    test_case(
      "the mode glyph is not focusable and does not intercept keys",
      `Quick,
      () => {
        let (glyph, _sent) = render_glyph();
        check(
          option(string),
          "no tabindex",
          None,
          attribute(glyph, "tabindex"),
        );
        check(option(string), "no role", None, attribute(glyph, "role"));
        check(
          option(string),
          "no aria-label",
          None,
          attribute(glyph, "aria-label"),
        );
        check(
          bool,
          "no keydown handler",
          false,
          has_handler(glyph, "onkeydown"),
        );
      },
    ),
  ],
);
