open Alcotest;
open Haz3lcore;
open Language;

/* The statics at a livelit projector's id describe the Projector node,
   and a text-loaded use adds a Parens layer; the model lookup has to see
   through both, or the livelit renders "No livelit found". The placeholder
   width comes from the livelit's own size only when the lookup succeeds. */
let infos_of_projectors = (source: string) => {
  let z =
    PersistentZipper.parse_text(~source="livelit test", ~root=Exp, source)
    |> Option.value_exn;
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

let info_of_first_projector = (source: string) =>
  switch (infos_of_projectors(source)) {
  | [first, ..._] => first
  | [] => failwith("no projector found in: " ++ source)
  };

let width_of = ((p: Piece.projector, info)): int => {
  let (module P) = ProjectorInit.to_module(p.kind);
  P.placeholder(p.model, info, _ => Util.Point.zero).horizontal;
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
  | Some(InfoMPat(_))
  | Some(Secondary(_))
  | None => failwith("no expression statics at the projector")
  };

/* The width a livelit declares for itself, so the tests below do not
   hard-code it. */
let declared_width_at = (info: ProjectorBase.info, llname: string): int =>
  switch (Ctx.lookup_livelit(exp_info(info).ctx, llname)) {
  | Some(ll) => ll.shape.horizontal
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
  | MPat(_)
  | Drv(_)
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
    LivelitProj.M.init(Exp(exp_info(info).user_term), p.syntax)
    |> Option.value_exn
    |> fst;
  LivelitProj.M.view({
    model,
    info,
    local: _ => Ui_effect.Ignore,
    local_quiet: _ => Ui_effect.Ignore,
    splices: [],
    splice_view: _ => Virtual_dom.Vdom.Node.none,
    splice_size: _ => {
      row: 0,
      col: 0,
    },
    parent: action => {
      switch (action) {
      | SetSyntax(segment) => on_syntax(segment)
      | SampleFocus(_)
      | Probe(_)
      | Remove
      | Escape(_)
      | EscapeToLineEnd(_)
      | JoinTextLines(_)
      | FocusById(_)
      | ToggleSyntax
      | SetTerm(_)
      | Unproject(_) => fail("unexpected action from the livelit")
      };
      Ui_effect.Ignore;
    },
    view_seg:
      (~background as _=?, ~classes as _=?, ~text_only as _=?, _, _) => Virtual_dom.Vdom.Node.none,
    status: {
      kind: p.kind,
      sort: Exp,
      indication: None,
      selected: false,
      error: false,
      warning: false,
      placement: p.placement,
    },
    core_settings: CoreSettings.on,
    col_width: 10.,
    row_height: 20.,
  }).
    inline
  |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn;
};

let tests = (
  "LivelitProj",
  [
    /* The placeholder is the livelit's declared width plus the columns
       for its syntax toggle at its left (LivelitProj.toggle_cols). The
       builtin `slider` these tests also used is gone on this branch,
       where a slider is a user livelit, so both uses here are `js`. */
    test_case("js livelit finds its definition", `Quick, () =>
      check(
        int,
        "placeholder width",
        declared_width({|^^livelit(^js("1 + 1", ""))|}, "js")
        + LivelitProj.toggle_cols,
        placeholder_width({|^^livelit(^js("1 + 1", ""))|}),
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
          /* the default, plus the toggle's columns, as for every use */
          ProjectorCore.Shape.inline(32).horizontal + LivelitProj.toggle_cols,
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
        let src = {|(^^livelit(^js("2 + 2", "")), ^^livelit(^js("1 + 1", "")))|};
        switch (infos_of_projectors(src)) {
        | [first, second] =>
          check(
            int,
            "first width",
            declared_width_at(snd(first), "js") + LivelitProj.toggle_cols,
            width_of(first),
          );
          check(
            int,
            "second width",
            declared_width_at(snd(second), "js") + LivelitProj.toggle_cols,
            width_of(second),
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
          Option.is_some(LivelitProj.M.init(init, [])),
        );
        check(
          bool,
          "not a livelit",
          true,
          Option.is_none(LivelitProj.M.init(Exp(int_lit(1)), [])),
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
        /* The builtin slider is gone on this branch: the slider is a user
           livelit, defined here as the playground's is. */
        let (p, info) =
          info_of_first_projector(
            "let ^slider = {type Model = Int; type Action = Int; "
            ++ "type Expansion = Int; let init = Pure(0); "
            ++ "let update = fun _m : Model -> fun a : Action -> Pure(a); "
            ++ "let view = fun m : Model -> Pure(Html.input([Attr.type_(\"range\"), "
            ++ "Attr.value(string_of_int(m)), "
            ++ "Attr.on_input(fun s -> int_of_string(s))])); "
            ++ "let expand = Functional(fun m : Model -> m)} in "
            ++ "^^livelit((( ^slider(50) )))",
          );
        let sent = ref(None);
        let view = view_of(~on_syntax=s => sent := Some(s), info, p);
        Virtual_dom_test_helpers.Node_helpers.(
          User_actions.input_text(
            select_first_exn(view, ~selector="input"),
            ~text="9",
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
  ],
);
