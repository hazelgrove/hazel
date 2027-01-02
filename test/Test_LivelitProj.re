open Alcotest;
open Haz3lcore;
open Language;

/* The statics at a livelit projector's id describe the Projector node,
   and a text-loaded use adds a Parens layer; the model lookup has to see
   through both, or the livelit renders "No livelit found". The placeholder
   width comes from the livelit's own size only when the lookup succeeds. */
let infos_at = (z: Zipper.t) => {
  let statics =
    CachedStatics.init(
      ~settings=CoreSettings.on,
      ~is_dynamic_term=false,
      ~stitch=Fun.id,
      ~root=Exp,
      z,
    );
  let parsed = MakeTerm.from_zip_for_sem(z, ~root=Exp);
  List.map(
    parsed.projector_list,
    ~f=id => {
      let p = Id.Map.find_exn(parsed.projectors, id);
      let info =
        ProjectorInfo.mk_info(
          ~show_implicit_quantifiers=CoreSettings.on.show_implicit_quantifiers,
          p,
          ~sample_focus=Sample.Focus.init,
          ~statics=statics.info_map,
          ~dynamics=Dynamics.Map.empty,
          ~elaborated=None,
        );
      (p, info);
    },
  );
};

let infos_of_projectors = (source: string) => {
  let z =
    PersistentZipper.parse_text(~source="livelit test", ~root=Exp, source)
    |> Option.value_exn;
  infos_at(z);
};

let info_of_first_projector = (source: string) =>
  switch (infos_of_projectors(source)) {
  | [first, ..._] => first
  | [] => failwith("no projector found in: " ++ source)
  };

let width_of = ((p: Piece.projector, info)): int => {
  let (module P) = ProjectorInit.to_module(p.kind);
  P.placeholder(p.model, info).horizontal;
};

let placeholder_width = (source: string): int =>
  width_of(info_of_first_projector(source));

/* The expression statics at a projector, which these tests all expect. */
let exp_info = (info: ProjectorBase.info): Info.exp =>
  switch (info.statics) {
  | Some(InfoExp(exp)) => exp
  | Some(InfoDrv(_))
  | Some(InfoPat(_))
  | Some(InfoTyp(_))
  | Some(InfoTPat(_))
  | Some(InfoMod(_))
  | Some(InfoSig(_))
  | Some(InfoHyp(_))
  | Some(InfoMPat(_))
  | Some(InfoLabel(_))
  | Some(Secondary(_))
  | None => failwith("no expression statics at the projector")
  };

/* The width a livelit declares for itself, so the tests below do not
   hard-code it. */
let declared_width_at = (info: ProjectorBase.info, llname: string): int =>
  switch (Ctx.lookup_livelit(exp_info(info).ctx, llname)) {
  | Some(ll) => ll.size.horizontal
  | None => failwith("livelit not in ctx: " ++ llname)
  };

let declared_width = (source: string, llname: string): int =>
  declared_width_at(snd(info_of_first_projector(source)), llname);

let int_lit = (n: int): Exp.t => Exp.fresh(Atom(Int(Bigint.of_int(n))));
let livelit_name = (name: string): Exp.t => Exp.fresh(LivelitName(name));
let ap = (dir, name, model): Exp.t =>
  Exp.fresh(Ap(dir, livelit_name(name), model));
let parens = (e: Exp.t): Exp.t => Exp.fresh(Parens(e));

/* The model of the livelit application in an Any, or None if it is not one. */
let model_of = (any: Any.t): option(Exp.t) =>
  switch (any) {
  | Exp(e) => Option.map(LivelitProj.Shape.livelit_app(e), ~f=snd)
  | Pat(_)
  | Typ(_)
  | Rul(_)
  | TPat(_)
  | Mod(_)
  | Sig(_)
  | Hyp(_)
  | MPat(_)
  | Drv(_)
  | Label(_)
  | Any () => None
  };

let check_model = (msg: string, expected: Exp.t, any: Any.t) =>
  switch (model_of(any)) {
  | Some(model) => check(bool, msg, true, phys_equal(model, expected))
  | None => fail(msg ++ ": no livelit application")
  };

/* The projector's view at the first projector in [source], reporting each
   segment it sends the editor to [on_syntax]. */
let view_of = (~on_syntax, info: ProjectorBase.info, p: Piece.projector) => {
  let model =
    LivelitProj.M.init(Exp(exp_info(info).user_term)) |> Option.value_exn;
  LivelitProj.M.view({
    model,
    info,
    local: _ => Ui_effect.Ignore,
    parent: action => {
      switch (action) {
      | SetSyntax(segment) => on_syntax(segment)
      | SampleFocus(_)
      | Probe(_)
      | Remove
      | Escape(_)
      | EscapeToLineEnd(_)
      | JoinTextLines(_)
      | FocusById(_) => fail("unexpected action from the livelit")
      };
      Ui_effect.Ignore;
    },
    drawers: Haz3lcore.ProjectorBase.View.no_drawers,
    view_typ: ProjectorStubs.view_typ,
    view_seg: ProjectorStubs.view_seg,
    status: {
      kind: p.kind,
      sort: Exp,
      editor_active: true,
      indication: None,
      selected: false,
      error: false,
      warning: false,
    },
    core_settings: CoreSettings.on,
  }).
    inline
  |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn;
};

let tests = (
  "LivelitProj",
  [
    test_case("js livelit finds its definition", `Quick, () =>
      check(
        int,
        "placeholder width",
        declared_width({|^^livelit(^js("1 + 1", ""))|}, "js"),
        placeholder_width({|^^livelit(^js("1 + 1", ""))|}),
      )
    ),
    test_case("slider livelit finds its definition", `Quick, () =>
      check(
        int,
        "placeholder width",
        declared_width("^^livelit(^slider(50))", "slider"),
        placeholder_width("^^livelit(^slider(50))"),
      )
    ),
    test_case(
      "placeholder without expression statics takes the default width",
      `Quick,
      () => {
        let (p, info) = info_of_first_projector("^^livelit(^slider(50))");
        check(
          int,
          "default width",
          ProjectorCore.Shape.inline(32).horizontal,
          width_of((
            p,
            {
              ...info,
              statics: None,
            },
          )),
        );
      },
    ),
    test_case(
      "two livelits in one program both resolve",
      `Quick,
      () => {
        let src = {|(^^livelit(^slider(50)), ^^livelit(^js("1 + 1", "")))|};
        switch (infos_of_projectors(src)) {
        | [slider, js] =>
          check(
            int,
            "slider width",
            declared_width_at(snd(slider), "slider"),
            width_of(slider),
          );
          check(
            int,
            "js width",
            declared_width_at(snd(js), "js"),
            width_of(js),
          );
        | ps =>
          fail(
            "expected 2 projectors, got " ++ string_of_int(List.length(ps)),
          )
        };
      },
    ),
    test_case(
      "the projector's statics hold a livelit application",
      `Quick,
      () => {
        let (_, info) = info_of_first_projector("^^livelit(^slider(50))");
        check(
          bool,
          "livelit_app finds it",
          true,
          Option.is_some(
            LivelitProj.Shape.livelit_app(exp_info(info).user_term),
          ),
        );
      },
    ),
    test_case(
      "livelit_app sees a Reverse application",
      `Quick,
      () => {
        let model = int_lit(1);
        check_model("model", model, Exp(ap(Reverse, "slider", model)));
      },
    ),
    test_case("livelit_app rejects non-livelit terms", `Quick, () =>
      check(
        bool,
        "plain application",
        true,
        Option.is_none(
          LivelitProj.Shape.livelit_app(
            Exp.fresh(Ap(Forward, Exp.fresh(Var("f")), int_lit(1))),
          ),
        ),
      )
    ),
    test_case(
      "init accepts livelit applications through wrappers",
      `Quick,
      () => {
        let init: Any.t =
          Exp(parens(parens(ap(Forward, "slider", int_lit(1)))));
        check(
          bool,
          "doubly parenthesised",
          true,
          Option.is_some(LivelitProj.M.init(init)),
        );
        check(
          bool,
          "not a livelit",
          true,
          Option.is_none(LivelitProj.M.init(Exp(int_lit(1)))),
        );
      },
    ),
    test_case(
      "replace_model_term: bare application",
      `Quick,
      () => {
        let updated = int_lit(9);
        let start: Any.t = Exp(ap(Forward, "slider", int_lit(1)));
        check_model(
          "updated",
          updated,
          LivelitProj.Shape.replace_model_term(updated, start),
        );
      },
    ),
    test_case(
      "replace_model_term: Reverse direction is kept",
      `Quick,
      () => {
        let updated = int_lit(9);
        let start: Any.t = Exp(ap(Reverse, "slider", int_lit(1)));
        let replaced = LivelitProj.Shape.replace_model_term(updated, start);
        switch (replaced) {
        | Exp({ term: Ap(Reverse, _, _), _ }) => ()
        /* Every other shape, of any sort, fails the assertion. */
        | _ => fail("direction changed")
        };
        check_model("updated", updated, replaced);
      },
    ),
    test_case(
      "replace_model_term: nested Parens",
      `Quick,
      () => {
        let updated = int_lit(9);
        let start: Any.t =
          Exp(parens(parens(ap(Forward, "slider", int_lit(1)))));
        let replaced = LivelitProj.Shape.replace_model_term(updated, start);
        switch (replaced) {
        | Exp({ term: Parens({ term: Parens({ term: Ap(_), _ }), _ }), _ }) =>
          ()
        /* Every other shape, of any sort, fails the assertion. */
        | _ => fail("Parens layers not kept")
        };
        check_model("updated", updated, replaced);
      },
    ),
    test_case(
      "replace_model_term: through the real Projector layer",
      `Quick,
      () => {
        let (_, info) = info_of_first_projector("^^livelit(^slider(50))");
        let updated = int_lit(9);
        let user_term = exp_info(info).user_term;
        let replaced =
          LivelitProj.Shape.replace_model_term(updated, Exp(user_term));
        switch (user_term.term, replaced) {
        | (Projector(_), Exp({ term: Projector(_), _ })) => ()
        /* Only the pair above passes, so any other form on either side,
           including ones added later, fails the assertion. */
        | (Projector(_), _) => fail("Projector layer not kept")
        | _ => fail("statics term is not a Projector")
        };
        check_model("updated", updated, replaced);
      },
    ),
    test_case(
      "replace_model_term: mixed Parens and Projector layers come back as they were",
      `Quick,
      () => {
        let (_, info) = info_of_first_projector("^^livelit(^slider(50))");
        let start: Any.t = Exp(parens(exp_info(info).user_term));
        let original =
          switch (model_of(start)) {
          | Some(model) => model
          | None => failwith("no livelit application under the layers")
          };
        /* Putting the model it already has back must change nothing: the
           equality covers each layer's form, order and id. */
        check(
          bool,
          "same layers",
          true,
          Stdlib.(==)(
            LivelitProj.Shape.replace_model_term(original, start),
            start,
          ),
        );
        let updated = int_lit(9);
        check_model(
          "updated",
          updated,
          LivelitProj.Shape.replace_model_term(updated, start),
        );
      },
    ),
    test_case(
      "replace_model_term: a non-livelit application is unchanged",
      `Quick,
      () => {
        let start: Any.t =
          Exp(Exp.fresh(Ap(Forward, Exp.fresh(Var("f")), int_lit(1))));
        check(
          bool,
          "same term",
          true,
          phys_equal(
            LivelitProj.Shape.replace_model_term(int_lit(9), start),
            start,
          ),
        );
      },
    ),
    test_case(
      "replace_model_term: non-livelit terms are unchanged",
      `Quick,
      () => {
        let start: Any.t = Exp(int_lit(1));
        check(
          bool,
          "same term",
          true,
          phys_equal(
            LivelitProj.Shape.replace_model_term(int_lit(9), start),
            start,
          ),
        );
      },
    ),
    test_case(
      "moving a slider under several layers keeps them",
      `Quick,
      () => {
        let (p, info) =
          info_of_first_projector("^^livelit((( ^slider(50) )))");
        let sent = ref(None);
        let view = view_of(~on_syntax=s => sent := Some(s), info, p);
        Virtual_dom_test_helpers.Node_helpers.(
          FakePage.control_hazel(
            select_first_exn(view, ~selector="input"),
            [],
            "oninput",
            "9",
          )
        );
        check(
          option(string),
          "syntax sent to the editor",
          Some("((^slider(9)))"),
          Option.map(sent^, ~f=s => Printer.of_segment(s)),
        );
      },
    ),
    test_case(
      "a click on js's Compute writes the result into the program",
      `Quick,
      () => {
        let (p, info) =
          info_of_first_projector({|^^livelit(^js("1 + 1", ""))|});
        let sent = ref([]);
        let view = view_of(~on_syntax=s => sent := [s, ...sent^], info, p);
        Virtual_dom_test_helpers.Node_helpers.(
          User_actions.click_on(select_first_exn(view, ~selector="button"))
        );
        check(
          list(string),
          "syntax sent to the editor",
          [{|^js("1 + 1", "2")|}],
          List.map(sent^, ~f=s => Printer.of_segment(s)),
        );
      },
    ),
    /* After a drag the slider keeps focus, and Ctrl+Z must reach the
       editor: the box around the livelit lets it bubble. */
    test_case(
      "the livelit's box lets Ctrl+Z on its slider bubble",
      `Quick,
      () => {
        let (p, info) = info_of_first_projector("^^livelit(^slider(50))");
        let view = view_of(~on_syntax=_ => (), info, p);
        let stopped = ref(false);
        Js_of_ocaml.Js.(
          Virtual_dom_test_helpers.Node_helpers.(
            trigger(
              select_first_exn(view, ~selector=".slider"),
              ~event_name="onkeydown",
              ~extra_fields=[
                ("ctrlKey", Unsafe.inject(_true)),
                ("metaKey", Unsafe.inject(_false)),
                (
                  "target",
                  Unsafe.inject(
                    Unsafe.obj([|
                      ("matches", Unsafe.inject(wrap_callback(_ => _false))),
                    |]),
                  ),
                ),
                (
                  "stopPropagation",
                  Unsafe.inject(wrap_callback(() => stopped := true)),
                ),
              ],
            )
          )
        );
        check(bool, "propagation stopped", false, stopped^);
      },
    ),
    /* A negative number is typed as a minus sign applied to a literal. */
    test_case("a livelit of a negative number shows its control", `Quick, () =>
      List.iter(
        ["slider", "emotion"],
        ~f=name => {
          let (p, info) =
            info_of_first_projector("^^livelit(^" ++ name ++ "(-5))");
          let sent = ref(None);
          let view = view_of(~on_syntax=s => sent := Some(s), info, p);
          Virtual_dom_test_helpers.Node_helpers.(
            FakePage.control_hazel(
              select_first_exn(view, ~selector="input"),
              [],
              "oninput",
              "9",
            )
          );
          check(
            option(string),
            name ++ ": syntax sent to the editor",
            Some("^" ++ name ++ "(9)"),
            Option.map(sent^, ~f=s => Printer.of_segment(s)),
          );
        },
      )
    ),
  ],
);
