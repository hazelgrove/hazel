open Alcotest;
open Haz3lcore;

/* Pins the behaviour of editor-core functions whose catch-all arms were
   replaced by explicit constructors, across every constructor the
   catch-all used to cover. */

module Kind = ProjectorCore.Kind;

let non_probe_kinds =
  List.filter(Kind.all, ~f=k => !Kind.equal(k, Kind.Probe));

let refractor_options = () => {
  let table_model = Triggers.refractor_model_of_opt(Probe, "table");
  check(bool, "probe has a table option", true, Option.is_some(table_model));
  let table_model = Option.value_exn(table_model);
  check(
    option(string),
    "probe model reads back as its option",
    Some("table"),
    Triggers.refractor_opt_of_model(Probe, table_model),
  );
  List.iter(
    non_probe_kinds,
    ~f=k => {
      check(
        option(string),
        Kind.name(k) ++ " has no options",
        None,
        Triggers.refractor_model_of_opt(k, "table"),
      );
      check(
        option(string),
        Kind.name(k) ++ " model has no option",
        None,
        Triggers.refractor_opt_of_model(k, table_model),
      );
    },
  );
};

let invoke_text = () => {
  let seg = [Piece.mk_grout(Convex)];
  let show_seg = s => Printer.of_segment(s);
  List.iter(non_probe_kinds, ~f=k =>
    check(
      string,
      Kind.name(k) ++ " text invoke is the plain invoke",
      show_seg(Triggers.refractor_to_invoke(k, seg)),
      show_seg(Triggers.refractor_to_invoke_text(k, seg)),
    )
  );
};

let selection_modes = () => {
  let sel = mode => Selection.mk(~mode, Segment.empty);
  check(
    bool,
    "normal is not a buffer",
    false,
    Selection.is_buffer(sel(Normal)),
  );
  check(
    bool,
    "parsed is a buffer",
    true,
    Selection.is_buffer(sel(Buffer(Parsed))),
  );
  check(
    bool,
    "unparsed is a buffer",
    true,
    Selection.is_buffer(sel(Buffer(Unparsed))),
  );
  check(
    string,
    "normal cls",
    "not-buffer",
    Selection.buffer_cls(sel(Normal)),
  );
  check(
    string,
    "parsed cls",
    "buffer-parsed",
    Selection.buffer_cls(sel(Buffer(Parsed))),
  );
  check(
    string,
    "unparsed cls",
    "buffer-unparsed",
    Selection.buffer_cls(sel(Buffer(Unparsed))),
  );
};

let clear_unparsed_buffer = () => {
  let content = [Piece.mk_grout(Convex)];
  let with_mode = mode => {
    let z = Zipper.init();
    {
      ...z,
      selection: Selection.mk(~mode, content),
    };
  };
  let kept = mode =>
    check(
      bool,
      Selection.show_mode(mode) ++ " kept",
      true,
      Selection.equal_mode(
        mode,
        Zipper.clear_unparsed_buffer(with_mode(mode)).selection.mode,
      )
      && List.length(
           Zipper.clear_unparsed_buffer(with_mode(mode)).selection.content,
         )
      == 1,
    );
  kept(Normal);
  kept(Buffer(Parsed));
  let cleared = Zipper.clear_unparsed_buffer(with_mode(Buffer(Unparsed)));
  check(
    bool,
    "unparsed buffer cleared",
    true,
    Selection.equal_mode(Normal, cleared.selection.mode)
    && List.is_empty(cleared.selection.content),
  );
};

let probe_is_definition_form = () => {
  open Language;
  module F = IdTagged.FreshGrammar;
  let e = F.Exp.empty_hole();
  let p = F.Pat.var("x");
  let t = F.Typ.int();
  let tp = F.TPat.var("T");
  let mp = F.MPat.var("M");
  let lbl = F.Label.label("a");
  let (base_map, _) = Statics.mk(CoreSettings.on, Ctx.empty, e);
  let base_exp_info =
    Option.value_exn(Statics.Map.lookup_exp(Exp.rep_id(e), base_map));
  let check_exp_term = (expected: bool, term: Exp.term) => {
    let id = Id.mk();
    let user_term: Exp.t = {
      term,
      annotation: IdTagged.IdTag.mk_internal([id]),
    };
    let info_map =
      Statics.Map.add_info(
        [id],
        InfoExp({
          ...base_exp_info,
          user_term,
        }),
        Statics.Map.empty,
      );
    check(
      bool,
      Exp.show_cls(Exp.cls_of_term(term)),
      expected,
      ProbePerform.is_definition_form(id, info_map),
    );
  };
  let def_terms: list(Exp.term) = [
    Let(p, e, e),
    ModuleExp(mp, e, e),
    Test(e),
    HintedTest(e, e),
  ];
  List.iter(def_terms, ~f=check_exp_term(true));
  let non_def_terms: list(Exp.term) = [
    Invalid("?"),
    EmptyHole,
    MultiHole([]),
    DynamicErrorHole(e, DivideByZero),
    Deferral(OutsideAp),
    Undefined,
    Atom(Int(Bigint.zero)),
    DrvQuote(Exp(Drv.Exp.fresh(ExpHole)), Exp),
    ListLit(([], t)),
    Constructor("A", None),
    Fun(p, e, None, None),
    TypFun(tp, e, None),
    Tuple([]),
    LabelLit("a"),
    Dot(e, lbl),
    LivelitName("l"),
    Var("x"),
    Theorem(Hyp.fresh(EmptyHole), e, e),
    Forall(p, e),
    FixF(p, e, None),
    TyAlias(tp, t, e),
    Use(t, e),
    Ap(Forward, e, e),
    TypAp(e, t),
    DeferredAp(e, []),
    If(e, e, e),
    Seq(e, e),
    Filter(Residue(0, (Step, One)), e),
    Closure(Environment.empty, e),
    Parens(e),
    Projector(
      {
        kind: Fold,
        model: "",
      },
      e,
    ),
    Cons(e, e, t),
    ListConcat(e, e, t),
    UnOp(Int(Minus), e),
    BinOp(Int(Plus), e, e),
    BuiltinFun("f"),
    Match(e, []),
    TupleExtension(e, e),
    Asc(e, t),
    Module([]),
  ];
  List.iter(non_def_terms, ~f=check_exp_term(false));
  /* InfoMod entries: ModLet, ModuleMod, and ModRenamed are definition forms;
     every other Mod.term variant is not. */
  let check_mod_term = (expected: bool, term: Mod.term) => {
    let id = Id.mk();
    let user_term: Mod.t = {
      term,
      annotation: IdTagged.IdTag.mk_internal([id]),
    };
    let info_map =
      Statics.Map.add_info(
        [id],
        InfoMod({
          id,
          user_term,
          cls: Mod(Mod.cls_of_term(term)),
          sort: Mod,
          ctx: Ctx.empty,
          ancestors: [],
          marks: [],
          ty: None,
          co_ctx: CoCtx.empty,
          scope_co_ctx: CoCtx.empty,
        }),
        Statics.Map.empty,
      );
    check(
      bool,
      Mod.show_cls(Mod.cls_of_term(term)),
      expected,
      ProbePerform.is_definition_form(id, info_map),
    );
  };
  let def_mod_terms: list(Mod.term) = [
    ModLet(p, e),
    ModuleMod(mp, e),
    ModRenamed([], p, e),
  ];
  List.iter(def_mod_terms, ~f=check_mod_term(true));
  let non_def_mod_terms: list(Mod.term) = [
    Invalid("?"),
    EmptyHole,
    MultiHole([]),
    ModType(tp, t),
    ModExp(e),
    ModVal("x", e),
  ];
  List.iter(non_def_mod_terms, ~f=check_mod_term(false));
  /* Non-InfoExp/InfoMod entries and missing ids are never definition forms. */
  let non_exp_root =
    F.Exp.multi_hole([
      Exp(Exp.fresh(Dot(F.Exp.empty_hole(), F.Label.label("a")))),
      Exp(Exp.fresh(DrvQuote(Exp(Drv.Exp.fresh(ExpHole)), Exp))),
      Exp(Exp.fresh(Theorem(Hyp.fresh(EmptyHole), e, e))),
      Mod(F.Mod.empty_hole()),
      Sig(F.Sig.empty_hole()),
      MPat(F.MPat.empty_hole()),
      Pat(F.Pat.var("x")),
      Typ(F.Typ.int()),
      TPat(F.TPat.var("T")),
    ]);
  let (non_exp_map, _) =
    Statics.mk(CoreSettings.on, Ctx.empty, non_exp_root);
  let sec_id = Id.mk();
  let non_exp_map =
    Statics.Map.add_info(
      [sec_id],
      Secondary({
        id: sec_id,
        cls: Secondary(Comment),
        sort: Exp,
        ctx: Ctx.empty,
      }),
      non_exp_map,
    );
  let seen_non_exp_kinds =
    Id.Map.fold(non_exp_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
      switch (info) {
      | InfoExp(_) => acc
      | InfoDrv(_) =>
        check(
          bool,
          "InfoDrv",
          false,
          ProbePerform.is_definition_form(id, non_exp_map),
        );
        ["drv", ...acc];
      | InfoPat(_) =>
        check(
          bool,
          "InfoPat",
          false,
          ProbePerform.is_definition_form(id, non_exp_map),
        );
        ["pat", ...acc];
      | InfoTyp(_) =>
        check(
          bool,
          "InfoTyp",
          false,
          ProbePerform.is_definition_form(id, non_exp_map),
        );
        ["typ", ...acc];
      | InfoTPat(_) =>
        check(
          bool,
          "InfoTPat",
          false,
          ProbePerform.is_definition_form(id, non_exp_map),
        );
        ["tpat", ...acc];
      | InfoMod(_) =>
        check(
          bool,
          "InfoMod",
          false,
          ProbePerform.is_definition_form(id, non_exp_map),
        );
        ["mod", ...acc];
      | InfoSig(_) =>
        check(
          bool,
          "InfoSig",
          false,
          ProbePerform.is_definition_form(id, non_exp_map),
        );
        ["sig", ...acc];
      | InfoHyp(_) =>
        check(
          bool,
          "InfoHyp",
          false,
          ProbePerform.is_definition_form(id, non_exp_map),
        );
        ["hyp", ...acc];
      | InfoMPat(_) =>
        check(
          bool,
          "InfoMPat",
          false,
          ProbePerform.is_definition_form(id, non_exp_map),
        );
        ["mpat", ...acc];
      | InfoLabel(_) =>
        check(
          bool,
          "InfoLabel",
          false,
          ProbePerform.is_definition_form(id, non_exp_map),
        );
        ["label", ...acc];
      | Secondary(_) =>
        check(
          bool,
          "Secondary",
          false,
          ProbePerform.is_definition_form(id, non_exp_map),
        );
        ["secondary", ...acc];
      }
    )
    |> List.dedup_and_sort(~compare=String.compare);
  check(
    list(string),
    "all non-InfoExp kinds covered",
    [
      "drv",
      "hyp",
      "label",
      "mod",
      "mpat",
      "pat",
      "secondary",
      "sig",
      "tpat",
      "typ",
    ],
    seen_non_exp_kinds,
  );
  check(
    bool,
    "missing id",
    false,
    ProbePerform.is_definition_form(Id.mk(), non_exp_map),
  );
};

let tests = (
  "ExhaustiveEditorCore",
  [
    test_case("refractor options are probe-only", `Quick, refractor_options),
    test_case("text invoke wraps only probes specially", `Quick, invoke_text),
    test_case("Selection buffer modes", `Quick, selection_modes),
    test_case("clear_unparsed_buffer by mode", `Quick, clear_unparsed_buffer),
    test_case(
      "ProbePerform.is_definition_form",
      `Quick,
      probe_is_definition_form,
    ),
  ],
);
