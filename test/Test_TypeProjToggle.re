/* The type probe's mode glyph (⇐ ⇒ ⇓ ↔) as rendered: a click on it cycles the
   reading, and its dblclick stops at the glyph, short of the offside's own
   toggle. */

open Alcotest;
open Language;
open Test_Statics_Prelude;
module H = Virtual_dom_test_helpers.Node_helpers;
module Probe = Haz3lcore.ProjectorBase.Cook(Haz3lcore.TypeProj.M);

/* A probe's info on the term these statics describe, with nothing run. */
let probe_info = (statics: Info.t): Haz3lcore.ProjectorBase.info => {
  id: Info.id_of(statics),
  syntax: [],
  statics: Some(statics),
  dynamics: None,
  elaborated: None,
  utility: Haz3lcore.ProjectorInfo.utility_shown,
};

/* Gather the statics and projector info for the `1` literal in [code]. */
let probe_on_one = (code: string): (Info.exp, Haz3lcore.ProjectorBase.info) => {
  let map = statics(parse_exp(code));
  let one =
    info_where(
      map,
      fun
      | Atom(Int(_)) => true
      /* Only an integer literal matches `1`; every other expression form,
         present or future, is not an integer literal. */
      | _ => false,
    );
  (one, probe_info(InfoExp(one)));
};

/* Render the offside view for [info] with [model] and return the rendered
   element alongside the recorded local actions. */
let render_offside =
    (~model: string, info: Haz3lcore.ProjectorBase.info)
    : (H.t, ref(list(string))) => {
  let sent = ref([]);
  let view =
    Probe.view({
      model,
      info,
      local: a => {
        sent := [a, ...sent^];
        Ui_effect.Ignore;
      },
      parent: _ => Ui_effect.Ignore,
      view_typ:
        (
          ~against as _=?,
          ~of_constructor as _=?,
          ~together as _=?,
          ~ctx as _,
          _,
        ) => Virtual_dom.Vdom.Node.none,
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
  (Option.value_exn(view.offside) |> H.unsafe_convert_exn, sent);
};

let render_glyph = (): (H.t, ref(list(string))) => {
  let (one, info) = probe_on_one("let x : Int = 1 in x");
  let model = Option.value_exn(Probe.init(Exp(one.user_term)));
  let (offside, sent) = render_offside(~model, info);
  (H.select_first_exn(offside, ~selector=".mode"), sent);
};

/* Step the probe on `1` in [code] [steps] times (by clicking `.mode`, or by
   double-clicking `.offside` when [via_offside_dblclick] is true) and return
   the sequence of displayed arrow glyphs from initial state onward. */
let cycle_glyphs =
    (~via_offside_dblclick=false, ~steps=3, code: string): list(string) => {
  let (one, info) = probe_on_one(code);
  let rec go = (remaining, model, acc) => {
    let (offside, sent) = render_offside(~model, info);
    let glyph = H.select_first_exn(offside, ~selector=".mode");
    let shown = H.inner_text(glyph);
    if (remaining <= 0) {
      List.rev([shown, ...acc]);
    } else {
      if (via_offside_dblclick) {
        H.trigger(offside, ~event_name="ondblclick");
      } else {
        H.User_actions.click_on(glyph);
      };
      let next_model =
        switch (sent^) {
        | [action] => Probe.update(model, info, action)
        | actions =>
          failf("expected one action, got %d", List.length(actions))
        };
      go(remaining - 1, next_model, [shown, ...acc]);
    };
  };
  go(steps, Option.value_exn(Probe.init(Exp(one.user_term))), []);
};

/* For each stored mode on each expression and pattern, a toggle changes the
   arrow. `Self` is stored by toggling while the types differ, and an edit can
   then make them agree, so it is asked of every term. */
let every_toggle_changes_the_arrow =
  QuickAndSlow.law(
    ~quick=50,
    ~count=100,
    "every toggle changes the arrow shown",
    QCheck_Util.arb_exp(~minimal_idents=true, 15),
    exp =>
    Id.Map.for_all(
      ~f=
        (statics: Info.t) =>
          switch (statics) {
          | InfoExp(_)
          | InfoPat(_) =>
            let info = probe_info(statics);
            /* Rendered once a mode: rendering is most of this law's time. */
            let glyphs =
              List.map(["Expected", "Self", "Dynamic"], ~f=model =>
                (
                  model,
                  render_offside(~model, info)
                  |> fst
                  |> H.select_first_exn(~selector=".mode")
                  |> H.inner_text,
                )
              );
            let glyph = List.Assoc.find_exn(glyphs, ~equal=String.equal);
            List.for_all(glyphs, ~f=((model, shown)) =>
              !
                String.equal(
                  shown,
                  glyph(Probe.update(model, info, "ToggleDisplay")),
                )
              || QCheck.Test.fail_reportf(
                   "the arrow stays %s from the %s mode",
                   shown,
                   model,
                 )
            );
          /* Type probes are for expressions and patterns. On a hole of another
             sort one can be put too, but has no type to show there. */
          | InfoDrv(_)
          | InfoTyp(_)
          | InfoTPat(_)
          | InfoMod(_)
          | InfoSig(_)
          | InfoMPat(_)
          | InfoLabel(_)
          | Secondary(_) => true
          },
      Test_Statics_Prelude.statics(exp),
    )
  );

let tests = (
  "TypeProjToggle",
  [
    test_case(
      "a double-click on the mode glyph does not reach the offside toggle",
      `Quick,
      () => {
        let (glyph, sent) = render_glyph();
        let stopped = ref(false);
        H.trigger(
          glyph,
          ~event_name="ondblclick",
          ~extra_fields=[
            (
              "stopPropagation",
              Js_of_ocaml.Js.Unsafe.inject(
                Js_of_ocaml.Js.wrap_callback(() => stopped := true),
              ),
            ),
          ],
        );
        check(list(string), "actions sent", [], sent^);
        check(bool, "dblclick stops at the glyph", true, stopped^);
      },
    ),
    test_case(
      "agreeing types cycle ↔ and ⇓ on every click or offside double-click",
      `Quick,
      () => {
        check(
          list(string),
          "clicking the mode glyph",
          ["↔", "⇓", "↔", "⇓"],
          cycle_glyphs("let x : Int = 1 in x"),
        );
        check(
          list(string),
          "double-clicking the offside view",
          ["↔", "⇓", "↔", "⇓"],
          cycle_glyphs(~via_offside_dblclick=true, "let x : Int = 1 in x"),
        );
      },
    ),
    test_case("disagreeing types keep the ⇐, ⇒, ⇓ cycle", `Quick, () =>
      check(
        list(string),
        "clicking the mode glyph",
        ["⇐", "⇒", "⇓", "⇐"],
        cycle_glyphs("let x : ? = 1 in x"),
      )
    ),
    test_case("no expected type keeps the ⇒ and ⇓ cycle", `Quick, () =>
      check(
        list(string),
        "clicking the mode glyph",
        ["⇒", "⇓", "⇒", "⇓"],
        cycle_glyphs("1"),
      )
    ),
  ]
  @ every_toggle_changes_the_arrow,
);
