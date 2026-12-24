/* The type probe's mode glyph (⇐ ⇒ ⇓) as rendered: a click on it cycles the
   reading, and stops there rather than also moving the caret. */

open Alcotest;
open Language;
open Test_Statics_Prelude;
module H = Virtual_dom_test_helpers.Node_helpers;
module Probe = Haz3lcore.ProjectorBase.Cook(Haz3lcore.TypeProj.M);

/* Render the probe over `let x : Int = 1 in x` (whose `1` has an expected
   type), and click its mode glyph. Returns the actions the probe sent to
   itself, and whether the click was stopped. */
let click_glyph = (~double=false, ~key=?, ()): (list(string), bool) => {
  let map = statics(parse_exp("let x : Int = 1 in x"));
  let one =
    info_where(
      map,
      fun
      | Atom(Int(_)) => true
      | _ => false,
    );
  let sent = ref([]);
  let stopped = ref(false);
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
  let fields = [
    (
      "stopPropagation",
      Js_of_ocaml.Js.Unsafe.inject(
        Js_of_ocaml.Js.wrap_callback(() => stopped := true),
      ),
    ),
  ];
  let glyph = H.select_first_exn(offside, ~selector=".mode");
  switch (key) {
  | Some(k) =>
    let key_fields = [
      (
        "preventDefault",
        Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.wrap_callback(() => ())),
      ),
      ("key", Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.string(k))),
      ("code", Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js.string(k))),
      ("ctrlKey", Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js._false)),
      ("shiftKey", Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js._false)),
      ("altKey", Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js._false)),
      ("metaKey", Js_of_ocaml.Js.Unsafe.inject(Js_of_ocaml.Js._false)),
    ];
    H.trigger(
      glyph,
      ~event_name="onkeydown",
      ~extra_fields=fields @ key_fields,
    );
  | None =>
    if (double) {
      H.trigger(glyph, ~event_name="ondblclick", ~extra_fields=fields);
    } else {
      H.User_actions.click_on(glyph, ~extra_event_fields=fields);
    }
  };
  (sent^, stopped^);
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
      "Enter and Space on the focused glyph toggle the reading", `Quick, () =>
      List.iter(
        ["Enter", " "],
        ~f=k => {
          let (sent, stopped) = click_glyph(~key=k, ());
          check(list(string), "actions sent", ["ToggleDisplay"], sent);
          check(bool, "key stops at the glyph", true, stopped);
        },
      )
    ),
    test_case(
      "other keys on the glyph do nothing",
      `Quick,
      () => {
        let (sent, stopped) = click_glyph(~key="a", ());
        check(list(string), "actions sent", [], sent);
        check(bool, "key not stopped", false, stopped);
      },
    ),
  ],
);
