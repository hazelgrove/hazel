/* Rename (#1292): renaming the binder at the caret, or the one the
   reference at the caret resolves to, together with every reference. */
open Alcotest;
open Haz3lcore;

/* Perform Rename(name) on init (¦ marks the caret); the printed result
   (with caret) or the failure. */
let rename = (init: string, name: string): result(string, Action.Failure.t) =>
  Test_Editing.perform_one(
    Rename(name),
    Test_Editing.parse_with_caret(init),
  )
  |> Result.map(~f=Test_Editing.printer);

let result =
  result(
    string,
    testable(Fmt.of_to_string(Action.Failure.show), Action.Failure.equal),
  );

let renames = (~name, init, new_name, expected) =>
  test_case(name, `Quick, () =>
    check(result, name, Ok(expected), rename(init, new_name))
  );

let refuses = (~name, init, new_name) =>
  test_case(name, `Quick, () =>
    switch (rename(init, new_name)) {
    | Ok(printed) => fail("Expected a refusal, got " ++ printed)
    | Error(CantRename(_)) => ()
    | Error(e) => fail("Expected CantRename, got " ++ Action.Failure.show(e))
    }
  );

let refuses_mentioning = (~name, ~substring, init, new_name) =>
  test_case(name, `Quick, () =>
    switch (rename(init, new_name)) {
    | Ok(printed) => fail("Expected a refusal, got " ++ printed)
    | Error(CantRename(msg)) =>
      check(
        bool,
        Printf.sprintf("expected %S in %S", substring, msg),
        true,
        Core.String.is_substring(msg, ~substring),
      )
    | Error(e) => fail("Expected CantRename, got " ++ Action.Failure.show(e))
    }
  );

/* Refused because new_name is not a name of the old one's kind there */
let invalid_name = (~name, init, new_name) =>
  test_case(name, `Quick, () =>
    check(
      result,
      name,
      Error(CantRename("\"" ++ new_name ++ "\" is not a valid name here.")),
      rename(init, new_name),
    )
  );

/* A partial selection must have two valid ends after a shortening. */
let selection_ends = () => {
  let selected = (input, name, expected) => {
    let z = Test_Editing.parse_zipper(input);
    check(string, "partial selection", input, Test_Editing.printer(z));
    switch (Test_Editing.perform_one(Rename(name), z)) {
    | Ok(after) =>
      let valid = Test_SelectionEdits.caret_is_in_a_token;
      check(bool, "focus", true, valid(after));
      check(bool, "anchor", true, valid(Zipper.toggle_focus(after)));
      check(string, input, expected, Test_Editing.printer(after));
    | Error(e) => fail(Action.Failure.show(e))
    };
  };
  selected("fun a§b¦ -> 0", "x", "fun §x¦ -> 0");
  selected("fun a¦b§ -> 0", "x", "fun ¦x§ -> 0");
  selected("fun a§b¦c -> abc", "xy", "fun x§y¦ -> xy");
  selected("fun abc -> a¦b§c", "xy", "fun xy -> x¦y§");
};

/* The shortcut registry must be able to unbind F2. */
let registry_owns_f2 = () => {
  let binding = overrides =>
    Web.ShortcutAction.hotkey(~overrides, RenameSymbol);
  check(option(string), "default", Some("F2"), binding([]));
  check(
    option(string),
    "rebound",
    Some("ctrl+r"),
    binding([("Rename Symbol", Some("ctrl+r"))]),
  );
  check(
    option(string),
    "unbound",
    None,
    binding([("Rename Symbol", None)]),
  );
  let open_ =
    Web.CodeEditable.Selection.handle_key_event(
      ~selection=(),
      Test_ArrowEscape.model_of(
        Test_Editing.parse_with_caret("let ¦x = 1 in x"),
      ),
      Test_ArrowEscape.plain_key("F2"),
    );
  check(
    bool,
    "editor leaves F2 to the registry",
    true,
    Option.is_none(open_),
  );
};

/* The context menu shows a rebound Rename as this platform writes it. */
let menu_shows_rebound_hotkey = () => {
  let zipper = Test_Editing.parse_with_caret("let ¦x = 1 in x");
  let syntax = CachedSyntax.init(zipper);
  let (info_map, elaborated) =
    Language.Statics.mk(
      Language.CoreSettings.on,
      Language.Builtins.ctx_init(None),
      MakeTerm.from_zip_for_sem(zipper, ~root=Exp).term,
    );
  let shown = (~mac, hotkey) => {
    let was = Util.Os.is_mac^;
    Util.Os.is_mac := mac;
    Fun.protect(
      ~finally=() => Util.Os.is_mac := was,
      () =>
        Web.ContextMenu.view(
          ~overrides=[("Rename Symbol", Some(hotkey))],
          ~inject=_ => Ui_effect.Ignore,
          ~inject_menu=_ => Ui_effect.Ignore,
          ~syntax,
          ~info_map,
          ~elaborated,
          ~font_metrics=Web.FontMetrics.init,
          ~model=Web.ContextMenu.Model.opened,
          zipper,
        )
        |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
        |> Virtual_dom_test_helpers.Node_helpers.inner_text,
    );
  };
  List.iter(
    ~f=
      ((mac, hotkey, expected)) => {
        let text = shown(~mac, hotkey);
        check(
          bool,
          hotkey ++ " as " ++ expected ++ " in " ++ text,
          true,
          Core.String.is_substring(
            text,
            ~substring="Rename Symbol " ++ expected,
          ),
        );
      },
    [
      (true, "cmd+shift+r", "⌘⇧R"),
      (true, "alt+enter", "⌥↩"),
      (false, "ctrl+shift+r", "Ctrl+Shift+R"),
      (false, "F2", "F2"),
    ],
  );
};

let exercise = (~prelude, ~impl, ~student, ~hidden) => {
  open Web;
  let spec =
    CodeExercise.blank_spec(
      ~title="Rename",
      ~module_name="Rename",
      ~point_distribution={
        test_validation: 10,
        mutation_testing: 40,
        impl_grading: 50,
      },
      ~required_tests=0,
      ~provided_tests=0,
      ~num_wrong_impls=0,
    );
  let parse = Test_Editing.parse_with_caret;
  CodeExerciseMode.Model.of_spec(
    ~settings=(),
    ~instructor_mode=false,
    {
      ...spec,
      prelude: parse(prelude),
      correct_impl: parse("¦0"),
      your_impl: parse(impl),
      your_tests: {
        ...spec.your_tests,
        tests: parse(student),
      },
      hidden_tests: {
        ...spec.hidden_tests,
        tests: parse(hidden),
      },
    },
  );
};

/* Whether the same edit is safe in all the programs using this source. */
let rename_in_exercise =
    (
      ~allowed,
      ~selection=Web.CodeExercise.YourImpl,
      ~impl="let ¦a = 1 in a",
      ~student="¦0",
      ~hidden="¦0",
      ~prelude="¦0",
      (),
    ) => {
  open Web;
  let model = exercise(~prelude, ~impl, ~student, ~hidden);
  switch (
    CodeExerciseMode.Update.update(
      ~settings={
        ...Settings.Model.init,
        instructor_mode: Poly.equal(selection, CodeExercise.Prelude),
      },
      ~schedule_action=(),
      Editor(selection, MainEditor(Perform(Rename("b")))),
      model,
    )
  ) {
  | updated =>
    let edited =
      CodeExercise.main_editor_of_state(~selection, updated.model.editors);
    check(bool, "no edit across cells", true, allowed);
    check(
      string,
      "renamed definition",
      "let ¦b = 1 in b",
      Test_Editing.printer(edited.state.zipper),
    );
  | exception (Action.Failure.Exception(CantRename(reason))) =>
    check(bool, "local edits succeed", false, allowed);
    check(
      string,
      "does not disclose test contents",
      "This change would affect another cell.",
      reason,
    );
  };
};

let rename_in_tutorial = (~allowed, ~wrapper=false, ~hidden, ()) => {
  open Web;
  let parse = Test_Editing.parse_with_caret;
  let spec: Tutorial.spec = {
    title: "Rename",
    module_name: "Rename",
    id: Id.mk(),
    version: 1,
    prompt: "",
    display_hint: "",
    task_reference: None,
    show_report: false,
    wrapper,
    your_impl: parse("let ¦a = 1 in a"),
    solution: None,
    hidden_tests: {
      tests: parse(hidden),
      hints: [],
    },
  };
  let model =
    TutorialMode.Model.of_spec(~settings=(), ~instructor_mode=false, spec);
  switch (
    TutorialMode.Update.update(
      ~settings=Settings.Model.init,
      ~schedule_action=(),
      Editor(YourImpl, MainEditor(Perform(Rename("b")))),
      model,
    )
  ) {
  | updated =>
    check(bool, "no edit across tutorial cells", true, allowed);
    check(
      string,
      "renamed definition",
      "let ¦b = 1 in b",
      Test_Editing.printer(updated.model.editors.your_impl.state.zipper),
    );
  | exception (Action.Failure.Exception(CantRename(reason))) =>
    check(bool, "local tutorial edits succeed", false, allowed);
    check(
      string,
      "does not disclose hidden tests",
      "This change would affect another cell.",
      reason,
    );
  };
};

let rename_in_derivation = (~allowed, ~jdmt, ()) => {
  open Web;
  let parse = Test_Editing.parse_with_caret;
  let spec = DerivationExercise.blank_spec(~title="Rename", ~module_name="R");
  let model =
    DerivationExerciseMode.Model.of_spec(
      ~settings=Language.CoreSettings.on,
      ~instructor_mode=false,
      {
        ...spec,
        setup: parse("let ¦a = 1 in a"),
        trees: [
          Util.Tree.Node(
            DerivationExercise.Abbr.Just({
              jdmt: parse(jdmt),
              rule: None,
            }),
            [],
          ),
        ],
      },
    );
  switch (
    DerivationExerciseMode.Update.update(
      ~settings=Settings.Model.init,
      ~schedule_action=(),
      Editor(Setup, MainEditor(Perform(Rename("b")))),
      model,
    )
  ) {
  | updated =>
    check(bool, "no edit across derivation cells", true, allowed);
    check(
      string,
      "renamed definition",
      "let ¦b = 1 in b",
      Test_Editing.printer(updated.model.editors.setup.state.zipper),
    );
  | exception (Action.Failure.Exception(CantRename(reason))) =>
    check(bool, "local derivation edits succeed", false, allowed);
    check(
      string,
      "refusal message",
      "This change would affect another cell.",
      reason,
    );
  };
};

let rename_in_theorem = (~allowed, ~theorem, ()) => {
  open Web;
  let parse = Test_Editing.parse_with_caret;
  let spec =
    TheoremExercise.{
      ...blank_spec(~title="Rename", ~module_name="R"),
      prelude: parse("¦0"),
      lemmas: parse("let ¦a = 1 in a"),
      theorem: parse(theorem),
    };
  let model = TheoremExerciseMode.Model.of_spec(spec);
  switch (
    TheoremExerciseMode.Update.update(
      ~settings=Settings.Model.init,
      Lemmas(MainEditor(Perform(Rename("b")))),
      model,
    )
  ) {
  | updated =>
    check(bool, "no edit across theorem cells", true, allowed);
    check(
      string,
      "renamed definition",
      "let ¦b = 1 in b",
      Test_Editing.printer(
        updated.model.cells.lemmas.editor.editor.state.zipper,
      ),
    );
  | exception (Action.Failure.Exception(CantRename(reason))) =>
    check(bool, "local theorem edits succeed", false, allowed);
    check(
      string,
      "refusal message",
      "This change would affect another cell.",
      reason,
    );
  };
};

/* ==================== Property law on closed module programs ==================== */

module RenameLaw = {
  open Language;

  /* Renaming a binder introduces no new static errors. */
  let no_new_error = (~before: Statics.Map.t, after: Statics.Map.t): bool =>
    !
      Id.Map.existsi(after, ~f=(~key, ~data) =>
        Info.is_error(data)
        && !(
             Id.Map.find(before, key)
             |> Option.value_map(~default=false, ~f=Info.is_error)
           )
      );

  /* Align a renamed member, type or constructor spelling in [before] with
     [after] only where the two values have the same shape and [before] has
     [old_name] where [after] has [new_name]. */
  let align_name = (~old_name, ~new_name, a, b) =>
    String.equal(a, old_name) && String.equal(b, new_name) ? new_name : a;

  let align_label = (~old_name, ~new_name, l1: Label.t, l2: Label.t): Label.t =>
    switch (l1.term, l2.term) {
    | (Label(a), Label(b)) => {
        ...l1,
        term: Label(align_name(~old_name, ~new_name, a, b)),
      }
    | (Label(_) | ExplicitNonlabel | EmptyHole | MultiHole(_) | Invalid(_), _) => l1
    };

  let align_tyvar = (~old_name, ~new_name, a: TyVar.t, b: TyVar.t): TyVar.t =>
    String.equal(TyVar.written(a), old_name)
    && String.equal(TyVar.written(b), new_name)
      ? TyVar.of_written(new_name) : a;

  let rec align_tpat = (~old_name, ~new_name, t1: TPat.t, t2: TPat.t): TPat.t =>
    switch (t1.term, t2.term) {
    | (Var(a), Var(b)) => {
        ...t1,
        term: Var(align_tyvar(~old_name, ~new_name, a, b)),
      }
    | (Param(h1, ps1), Param(h2, _)) => {
        ...t1,
        term: Param(align_tpat(~old_name, ~new_name, h1, h2), ps1),
      }
    | (Parens(a), Parens(b)) => {
        ...t1,
        term: Parens(align_tpat(~old_name, ~new_name, a, b)),
      }
    | (
        Var(_) | Param(_) | Parens(_) | Tuple(_) | Invalid(_) | EmptyHole |
        MultiHole(_),
        _,
      ) => t1
    };

  let align_typ_ctor = (~old_name, ~new_name, ty: Typ.t): Typ.t =>
    Typ.map_term(
      ~f_typ=
        (continue, t) =>
          switch (t.term) {
          | Sum(variants) =>
            continue({
              ...t,
              term:
                Sum(
                  List.map(
                    variants,
                    ~f=
                      fun
                      | ConstructorMap.Variant(c, ann, payload)
                          when String.equal(c, old_name) =>
                        ConstructorMap.Variant(new_name, ann, payload)
                      | (ConstructorMap.Variant(_) | BadEntry(_)) as v => v,
                  ),
                ),
            })
          /* Only Sum variants carry constructor names inside TypAp arguments. */
          | _ => continue(t)
          },
      ty,
    );

  let rec align_pat =
          (~member=false, ~old_name, ~new_name, p1: Pat.t, p2: Pat.t): Pat.t => {
    let go = align_pat(~member, ~old_name, ~new_name);
    let (term1, rewrap) = Pat.unwrap(p1);
    switch (term1, Pat.term_of(p2)) {
    | (Parens(a), _) => go(a, p2)
    | (_, Parens(b)) => go(p1, b)
    | (Asc(a, _), _) => go(a, p2)
    | (_, Asc(b, _)) => go(p1, b)
    | (Var(a), Var(b)) when member =>
      Var(align_name(~old_name, ~new_name, a, b)) |> rewrap
    | (Constructor(a, t), Constructor(b, _)) =>
      Constructor(align_name(~old_name, ~new_name, a, b), t) |> rewrap
    | (Projector(d, a), Projector(_, b)) =>
      Projector(d, go(a, b)) |> rewrap
    | (Tuple(as_), Tuple(bs)) when List.length(as_) == List.length(bs) =>
      Tuple(
        List.map2_exn(as_, bs, ~f=(a, b) =>
          TupleEntry.map(x => go(x, TupleEntry.value(b)), a)
        ),
      )
      |> rewrap
    | (ListLit(as_), ListLit(bs)) when List.length(as_) == List.length(bs) =>
      ListLit(List.map2_exn(as_, bs, ~f=go)) |> rewrap
    | (Cons(a1, a2), Cons(b1, b2)) =>
      Cons(go(a1, b1), go(a2, b2)) |> rewrap
    | (Ap(a1, a2), Ap(b1, b2)) => Ap(go(a1, b1), go(a2, b2)) |> rewrap
    | (Qualified(a, l1), Qualified(b, l2)) =>
      Qualified(
        align_exp(~old_name, ~new_name, a, b),
        align_label(~old_name, ~new_name, l1, l2),
      )
      |> rewrap
    | (
        Var(_) | Constructor(_) | Projector(_) | Tuple(_) | ListLit(_) | Cons(_) |
        Ap(_) |
        Qualified(_) |
        Wild |
        Atom(_) |
        LabelLit(_) |
        TypeParams(_) |
        Invalid(_) |
        EmptyHole |
        MultiHole(_),
        _,
      ) => p1
    };
  }
  and align_mpat =
      (~member=false, ~old_name, ~new_name, m1: MPat.t, m2: MPat.t): MPat.t =>
    switch (m1.term, m2.term) {
    | (Var(a), Var(b)) when member => {
        ...m1,
        term: Var(align_name(~old_name, ~new_name, a, b)),
      }
    | (Asc(a, t), Asc(b, _)) => {
        ...m1,
        term: Asc(align_mpat(~member, ~old_name, ~new_name, a, b), t),
      }
    | (Arguments(a, ps), Arguments(b, _)) => {
        ...m1,
        term: Arguments(align_mpat(~member, ~old_name, ~new_name, a, b), ps),
      }
    | (TypeParams(a, tps), TypeParams(b, _)) => {
        ...m1,
        term:
          TypeParams(align_mpat(~member, ~old_name, ~new_name, a, b), tps),
      }
    | (
        Var(_) | Asc(_) | Arguments(_) | TypeParams(_) | Invalid(_) | EmptyHole |
        MultiHole(_),
        _,
      ) => m1
    }
  and align_mod = (~old_name, ~new_name, m1: Mod.t, m2: Mod.t): Mod.t =>
    switch (m1.term, m2.term) {
    | (ModVal(a, e1), ModVal(b, e2)) => {
        ...m1,
        term:
          ModVal(
            align_name(~old_name, ~new_name, a, b),
            align_exp(~old_name, ~new_name, e1, e2),
          ),
      }
    | (ModType(tp1, t), ModType(tp2, _)) => {
        ...m1,
        term: ModType(align_tpat(~old_name, ~new_name, tp1, tp2), t),
      }
    | (ModLet(p1, e1), ModLet(p2, e2)) => {
        ...m1,
        term:
          ModLet(
            align_pat(~member=true, ~old_name, ~new_name, p1, p2),
            align_exp(~old_name, ~new_name, e1, e2),
          ),
      }
    | (ModRenamed(ls1, p1, e1), ModRenamed(ls2, p2, e2))
        when List.length(ls1) == List.length(ls2) => {
        ...m1,
        term:
          ModRenamed(
            List.map2_exn(ls1, ls2, ~f=((k1, v1), (_, v2)) =>
              (k1, align_name(~old_name, ~new_name, v1, v2))
            ),
            align_pat(~member=true, ~old_name, ~new_name, p1, p2),
            align_exp(~old_name, ~new_name, e1, e2),
          ),
      }
    | (ModuleMod(mp1, e1), ModuleMod(mp2, e2)) => {
        ...m1,
        term:
          ModuleMod(
            align_mpat(~member=true, ~old_name, ~new_name, mp1, mp2),
            align_exp(~old_name, ~new_name, e1, e2),
          ),
      }
    | (ModExp(e1), ModExp(e2)) => {
        ...m1,
        term: ModExp(align_exp(~old_name, ~new_name, e1, e2)),
      }
    | (
        ModVal(_) | ModType(_) | ModLet(_) | ModRenamed(_) | ModuleMod(_) |
        ModExp(_) |
        Invalid(_) |
        EmptyHole |
        MultiHole(_),
        _,
      ) => m1
    }
  and align_exp = (~old_name, ~new_name, e1: Exp.t, e2: Exp.t): Exp.t => {
    let go = align_exp(~old_name, ~new_name);
    let go_pat = align_pat(~old_name, ~new_name);
    let (term1, rewrap) = Exp.unwrap(e1);
    switch (term1, Exp.term_of(e2)) {
    | (Parens(a), _) => go(a, e2)
    | (_, Parens(b)) => go(e1, b)
    | (Asc(a, _), _) => go(a, e2)
    | (_, Asc(b, _)) => go(e1, b)
    | (Module(is1), Module(is2)) when List.length(is1) == List.length(is2) =>
      Module(List.map2_exn(is1, is2, ~f=align_mod(~old_name, ~new_name)))
      |> rewrap
    | (Tuple(as_), Tuple(bs)) when List.length(as_) == List.length(bs) =>
      Tuple(
        List.map2_exn(as_, bs, ~f=(a, b) =>
          TupleEntry.map(x => go(x, TupleEntry.value(b)), a)
        ),
      )
      |> rewrap
    | (ListLit((as_, t)), ListLit((bs, _)))
        when List.length(as_) == List.length(bs) =>
      ListLit((List.map2_exn(as_, bs, ~f=go), t)) |> rewrap
    | (Cons(a1, a2, t), Cons(b1, b2, _)) =>
      Cons(go(a1, b1), go(a2, b2), t) |> rewrap
    | (ListConcat(a1, a2, t), ListConcat(b1, b2, _)) =>
      ListConcat(go(a1, b1), go(a2, b2), t) |> rewrap
    | (Projector(d, a), Projector(_, b)) =>
      Projector(d, go(a, b)) |> rewrap
    | (Dot(a, l1), Dot(b, l2)) =>
      Dot(go(a, b), align_label(~old_name, ~new_name, l1, l2)) |> rewrap
    | (Constructor(a, t), Constructor(b, _)) =>
      Constructor(align_name(~old_name, ~new_name, a, b), t) |> rewrap
    | (Fun(p1, a, t, n), Fun(p2, b, _, _)) =>
      Fun(go_pat(p1, p2), go(a, b), t, n) |> rewrap
    | (TypFun(tp, a, n), TypFun(_, b, _)) =>
      TypFun(tp, go(a, b), n) |> rewrap
    | (FixF(p1, a, env), FixF(p2, b, _)) =>
      FixF(go_pat(p1, p2), go(a, b), env) |> rewrap
    | (Ap(d, a1, a2), Ap(_, b1, b2)) =>
      Ap(d, go(a1, b1), go(a2, b2)) |> rewrap
    | (TypAp(a, t1), TypAp(b, t2)) =>
      let t1' = align_typ_ctor(~old_name, ~new_name, t1);
      TypAp(go(a, b), Equality.semantic.typ(t1', t2) ? t1' : t1) |> rewrap;
    | (DeferredAp(a, as_), DeferredAp(b, bs))
        when List.length(as_) == List.length(bs) =>
      DeferredAp(
        go(a, b),
        List.map2_exn(as_, bs, ~f=(x, y) =>
          TupleEntry.map(u => go(u, TupleEntry.value(y)), x)
        ),
      )
      |> rewrap
    | (If(c1, a1, a2), If(c2, b1, b2)) =>
      If(go(c1, c2), go(a1, b1), go(a2, b2)) |> rewrap
    | (Let(p1, d1, b1), Let(p2, d2, b2)) =>
      Let(go_pat(p1, p2), go(d1, d2), go(b1, b2)) |> rewrap
    | (Match(s1, rs1), Match(s2, rs2))
        when List.length(rs1) == List.length(rs2) =>
      Match(
        go(s1, s2),
        List.map2_exn(rs1, rs2, ~f=((p1, x1), (p2, x2)) =>
          (go_pat(p1, p2), go(x1, x2))
        ),
      )
      |> rewrap
    | (BinOp(op, a1, a2), BinOp(_, b1, b2)) =>
      BinOp(op, go(a1, b1), go(a2, b2)) |> rewrap
    | (UnOp(op, a), UnOp(_, b)) => UnOp(op, go(a, b)) |> rewrap
    | (Seq(a1, a2), Seq(b1, b2)) => Seq(go(a1, b1), go(a2, b2)) |> rewrap
    | (Test(a), Test(b)) => Test(go(a, b)) |> rewrap
    | (HintedTest(a, h), HintedTest(b, _)) =>
      HintedTest(go(a, b), h) |> rewrap
    | (TyAlias(tp1, t, a), TyAlias(_, _, b)) =>
      TyAlias(tp1, t, go(a, b)) |> rewrap
    | (ModuleExp(mp1, d1, b1), ModuleExp(_, d2, b2)) =>
      ModuleExp(mp1, go(d1, d2), go(b1, b2)) |> rewrap
    | (TupleExtension(a1, a2), TupleExtension(b1, b2)) =>
      TupleExtension(go(a1, b1), go(a2, b2)) |> rewrap
    | (Theorem(h, d1, b1), Theorem(_, d2, b2)) =>
      Theorem(h, go(d1, d2), go(b1, b2)) |> rewrap
    | (Forall(p1, a), Forall(p2, b)) =>
      Forall(go_pat(p1, p2), go(a, b)) |> rewrap
    | (Use(u, a), Use(_, b)) => Use(u, go(a, b)) |> rewrap
    | (Filter(f, a), Filter(_, b)) => Filter(f, go(a, b)) |> rewrap
    | (Closure(env, a), Closure(_, b)) => Closure(env, go(a, b)) |> rewrap
    | (
        Module(_) | Tuple(_) | ListLit(_) | Cons(_) | ListConcat(_) |
        Projector(_) |
        Dot(_) |
        Constructor(_) |
        Fun(_) |
        TypFun(_) |
        FixF(_) |
        Ap(_) |
        TypAp(_) |
        DeferredAp(_) |
        If(_) |
        Let(_) |
        Match(_) |
        BinOp(_) |
        UnOp(_) |
        Seq(_) |
        Test(_) |
        HintedTest(_) |
        TyAlias(_) |
        ModuleExp(_) |
        TupleExtension(_) |
        Theorem(_) |
        Forall(_) |
        Use(_) |
        Filter(_) |
        Closure(_) |
        Invalid(_) |
        EmptyHole |
        MultiHole(_) |
        DynamicErrorHole(_) |
        Undefined |
        Deferral(_) |
        Atom(_) |
        Var(_) |
        BuiltinFun(_) |
        LabelLit(_) |
        LivelitName(_) |
        DrvQuote(_),
        _,
      ) => e1
    };
  };

  let value_eq =
    Equality.(
      equality({
        ...semantic_settings,
        ignore_ascriptions: true,
        ignore_constructor_types: true,
        ignore_function_types: true,
      })
    ).
      exp;

  /* Type-alias wrappers inside unevaluated closure bodies have no runtime
     effect (just like ascriptions) and substitution may insert them when a
     renamed constructor shares a name with a type in scope. */
  let strip_tyalias = {
    let rec peel = (e: Exp.t) =>
      switch (e.term) {
      | TyAlias(_, _, body) => peel(body)
      /* Every other form is preserved while peeling TyAlias wrappers. */
      | _ => e
      };
    Exp.map_term(~f_exp=(continue, e) => continue(peel(e)));
  };

  /* Renaming a binder preserves the evaluated value, with the renamed member
     taking its new name in the value. */
  let same_value =
      (~old_name: string, ~new_name: string, before: Exp.t, after: Exp.t)
      : bool => {
    let before = strip_tyalias(before);
    let after = strip_tyalias(after);
    let aligned = align_exp(~old_name, ~new_name, before, after);
    value_eq(
      TyVar_Util.exp_as_written(aligned),
      TyVar_Util.exp_as_written(after),
    );
  };

  let is_member_binder =
      (info_map: Statics.Map.t, id: Id.t, info: Info.t): bool => {
    let rec climb =
      fun
      | [] => None
      | [anc, ...rest] =>
        switch (Statics.Map.lookup(anc, info_map)) {
        | Some(InfoPat(_) | InfoMPat(_) | InfoTPat(_)) => climb(rest)
        | Some(InfoMod(mi)) => Some(`Mod(mi))
        | Some(InfoSig(si)) => Some(`Sig(si))
        | Some(
            InfoDrv(_) | InfoExp(_) | InfoTyp(_) | InfoHyp(_) | InfoLabel(_) |
            Secondary(_),
          )
        | None => None
        };
    switch (climb(Info.ancestors_of(info))) {
    | Some(`Sig({ user_term, _ })) =>
      switch (user_term.term) {
      | SigType(tp, _) =>
        Option.exists(TPat.alias_head(tp), ~f=((_, head, _)) =>
          Id.equal(TPat.rep_id(head), id)
        )
      | SigLet(_)
      | SigModule(_) =>
        Option.exists(Sig.declared_value(user_term), ~f=((_, bid)) =>
          Id.equal(bid, id)
        )
      | SigHole(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => false
      }
    | Some(`Mod({ user_term, _ })) =>
      switch (user_term.term) {
      | ModType(tp, _) =>
        Option.exists(TPat.alias_head(tp), ~f=((_, head, _)) =>
          Id.equal(TPat.rep_id(head), id)
        )
      | ModLet(_)
      | ModRenamed(_)
      | ModuleMod(_) =>
        Option.exists(Mod.binder(user_term), ~f=pat =>
          List.exists(Pat.bindings(pat), ~f=(b: Binding.t) =>
            Id.equal(b.id, id)
          )
        )
      | ModVal(_)
      | ModExp(_)
      | Invalid(_)
      | EmptyHole
      | MultiHole(_) => false
      }
    | None => false
    };
  };

  let binders_of = (info_map: Statics.Map.t): list((Id.t, string, bool)) =>
    Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
      if (!Id.equal(id, Info.id_of(info))) {
        acc;
      } else {
        let is_member = is_member_binder(info_map, id, info);
        switch (info) {
        | InfoPat({ user_term: { term: Var(x), _ }, _ })
        | InfoMPat({ user_term: { term: Var(x), _ }, _ }) => [
            (id, x, is_member),
            ...acc,
          ]
        | InfoTPat({ user_term: { term: Var(x), _ }, _ }) => [
            (id, TyVar.written(x), is_member),
            ...acc,
          ]
        | InfoTyp({
            user_term: { term: Var(x), _ },
            expects:
              TypExpectation.ConstructorExpected(_) |
              TypExpectation.VariantExpected(_),
            _,
          }) => [
            (id, TyVar.written(x), is_member),
            ...acc,
          ]
        | InfoDrv(_)
        | InfoExp(_)
        | InfoPat(_)
        | InfoTyp(_)
        | InfoTPat(_)
        | InfoMod(_)
        | InfoSig(_)
        | InfoHyp(_)
        | InfoMPat(_)
        | InfoLabel(_)
        | Secondary(_) => acc
        };
      }
    );

  let evaluate_limited = (elab: Exp.t): option(Exp.t) =>
    switch (
      Evaluator.evaluate_and_limit(
        ~env=Builtins.env_init,
        ~step_limit=20_000,
        elab,
      )
    ) {
    | LimitedCompleted((v, _)) => Some(v)
    | StepLimitExceeded => None
    };

  let statics_and_elab = (z: Zipper.t) =>
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Operators.default_mode)),
      MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
    );

  let zipper_of_exp = (exp: Exp.t): Zipper.t =>
    ExpToSegment.exp_to_segment(
      ~ctx=ExpToSegment.in_scope_everywhere,
      ~settings=ExpToSegment.Settings.editable(~inline=false),
      exp,
    )
    |> Zipper.unzip;

  let member_renamed =
    QuickAndSlow.aim(~minimum=10, "renamed a module member");
  let member_refused =
    QuickAndSlow.aim(
      ~minimum=10,
      "refused a signature or escaping member rename",
    );
  let plain_renamed =
    QuickAndSlow.aim(~minimum=10, "renamed an ordinary binder");

  type draw = {
    source: string,
    binder_pick: int,
    prefer_member: bool,
    name_pick: int,
    use_fresh: bool,
  };

  let gen_draw: QCheck.Gen.t(draw) = {
    open QCheck.Gen;
    let* shadows = bool;
    let options = {
      ...Programs.running,
      shadows,
      quotations: false,
      size: QuickAndSlow.is_quick_run ? 1 : 3,
    };
    let* source = Programs.gen(options);
    let* binder_pick = int_bound(1000);
    let* prefer_member = bool;
    let* name_pick = int_bound(1000);
    let+ use_fresh = int_bound(3) |> map(n => n == 0);
    {
      source,
      binder_pick,
      prefer_member,
      name_pick,
      use_fresh,
    };
  };

  let law =
    QuickAndSlow.law(
      ~quick=3,
      ~count=300,
      ~aims=[member_renamed, member_refused, plain_renamed],
      "renaming a binder in a closed program keeps errors and value",
      QCheck.make(
        ~print=
          d =>
            Printf.sprintf(
              "binder#%d (prefer_member=%b, fresh=%b, name#%d):\n%s",
              d.binder_pick,
              d.prefer_member,
              d.use_fresh,
              d.name_pick,
              d.source,
            ),
        gen_draw,
      ),
      d => {
        let z = zipper_of_exp(Programs.parse(d.source));
        let (before_map, before_elab) = statics_and_elab(z);
        let all_binders = binders_of(before_map);
        let members = List.filter(all_binders, ~f=((_, _, m)) => m);
        let pool =
          d.prefer_member && !List.is_empty(members) ? members : all_binders;
        QCheck.assume(!List.is_empty(pool));
        let (target_id, old_name, is_member) =
          List.nth_exn(pool, d.binder_pick mod List.length(pool));
        let is_upper =
          String.length(old_name) > 0 && Char.is_uppercase(old_name.[0]);
        let same_case = list =>
          List.filter_map(list, ~f=((_, n, _)) =>
            if (!String.equal(n, old_name)
                && String.length(n) > 0
                && Bool.equal(Char.is_uppercase(n.[0]), is_upper)) {
              Some(n);
            } else {
              None;
            }
          )
          |> List.dedup_and_sort(~compare=String.compare);
        let candidate_names =
          switch (is_member ? same_case(members) : []) {
          | [_, ..._] as ms => ms
          | [] => same_case(all_binders)
          };
        let fresh = is_upper ? "RenamedT" : "renamed_v";
        let new_name =
          if (d.use_fresh || List.is_empty(candidate_names)) {
            fresh;
          } else {
            List.nth_exn(
              candidate_names,
              d.name_pick mod List.length(candidate_names),
            );
          };
        switch (Move.jump_to_id_indicated(z, target_id)) {
        | None => true
        | Some(z_at) =>
          switch (Rename.go(~root=Exp, new_name, z_at)) {
          | Error(_) =>
            if (is_member) {
              QuickAndSlow.reach(member_refused);
            };
            true;
          | Ok(z_after) =>
            let (after_map, after_elab) = statics_and_elab(z_after);
            if (!no_new_error(~before=before_map, after_map)) {
              QCheck.Test.fail_reportf(
                "no_new_error failed renaming %s -> %s\nbefore:\n%s\nafter:\n%s\nerrors:\n%s",
                old_name,
                new_name,
                Printer.of_zipper(z_at),
                Printer.of_zipper(z_after),
                String.concat(~sep="\n", ErrorPrint.all(after_map)),
              );
            };
            switch (
              evaluate_limited(before_elab),
              evaluate_limited(after_elab),
            ) {
            | (Some(v_before), Some(v_after)) =>
              if (!same_value(~old_name, ~new_name, v_before, v_after)) {
                QCheck.Test.fail_reportf(
                  "same_value failed renaming %s -> %s\nbefore:\n%s\nafter:\n%s\nv_before: %s\nv_after:  %s",
                  old_name,
                  new_name,
                  Printer.of_zipper(z_at),
                  Printer.of_zipper(z_after),
                  Test_Evaluator_Prelude.printed_with_ascriptions(v_before),
                  Test_Evaluator_Prelude.printed_with_ascriptions(v_after),
                );
              };
              QuickAndSlow.reach(is_member ? member_renamed : plain_renamed);
              true;
            | (None, _)
            | (_, None) => true
            };
          }
        };
      },
    );
};

let tests = (
  "Rename",
  [
    test_case("both ends of a shortened selection", `Quick, selection_ends),
    test_case("F2 respects shortcut overrides", `Quick, registry_owns_f2),
    test_case(
      "the menu shows a rebound shortcut",
      `Quick,
      menu_shows_rebound_hotkey,
    ),
    test_case("tutorial hidden tests use implementation", `Quick, () =>
      rename_in_tutorial(~allowed=false, ~hidden="¦a", ())
    ),
    test_case("tutorial private definition", `Quick, () =>
      rename_in_tutorial(~allowed=true, ~hidden="¦0", ())
    ),
    test_case("wrapped tutorial local definition", `Quick, () =>
      rename_in_tutorial(~allowed=true, ~wrapper=true, ~hidden="¦answer", ())
    ),
    test_case("derivation judgment uses setup", `Quick, () =>
      rename_in_derivation(~allowed=false, ~jdmt="¦a", ())
    ),
    test_case("derivation private setup definition", `Quick, () =>
      rename_in_derivation(~allowed=true, ~jdmt="¦0", ())
    ),
    test_case("theorem uses lemma definition", `Quick, () =>
      rename_in_theorem(~allowed=false, ~theorem="¦a", ())
    ),
    test_case("theorem private lemma definition", `Quick, () =>
      rename_in_theorem(~allowed=true, ~theorem="¦0", ())
    ),
    test_case("student tests use implementation", `Quick, () =>
      rename_in_exercise(~allowed=false, ~student="¦a", ())
    ),
    test_case("hidden tests use implementation", `Quick, () =>
      rename_in_exercise(~allowed=false, ~hidden="¦a", ())
    ),
    test_case("capture in hidden tests", `Quick, () =>
      rename_in_exercise(
        ~allowed=false,
        ~prelude="let b = 2 in ¦b",
        ~hidden="¦b",
        (),
      )
    ),
    test_case("unrelated test binding", `Quick, () =>
      rename_in_exercise(~allowed=true, ~student="let a = 0 in ¦a", ())
    ),
    test_case("instructor edits a private prelude name", `Quick, () =>
      rename_in_exercise(
        ~allowed=true,
        ~selection=Prelude,
        ~prelude="let ¦a = 1 in a",
        ~impl="¦0",
        (),
      )
    ),
    test_case("a prelude definition used by the implementation", `Quick, () =>
      rename_in_exercise(
        ~allowed=false,
        ~selection=Prelude,
        ~prelude="let ¦a = 1 in a",
        ~impl="¦a",
        (),
      )
    ),
    renames(
      ~name="from a reference",
      "let x = 1 in x + ¦x",
      "count",
      "let count = 1 in count + ¦count",
    ),
    renames(
      ~name="from the binder",
      "let ¦x = 1 in x + x",
      "y",
      "let ¦y = 1 in y + y",
    ),
    renames(
      ~name="function parameter",
      "fun ¦x -> x + 1",
      "n",
      "fun ¦n -> n + 1",
    ),
    renames(
      ~name="binder inside a tuple pattern",
      "let (a, ¦b) = (1, 2) in a + b",
      "c",
      "let (a, ¦c) = (1, 2) in a + c",
    ),
    renames(
      ~name="only the indicated binding, not a shadowed one",
      "let ¦x = 1 in let y = x in let x = 2 in x + y",
      "z",
      "let ¦z = 1 in let y = z in let x = 2 in x + y",
    ),
    renames(
      ~name="the inner of two shadowing bindings",
      "let x = 1 in let x = x + 1 in ¦x",
      "x2",
      "let x = 1 in let x2 = x + 1 in ¦x2",
    ),
    renames(
      ~name="shadowing a name the scope does not use",
      "let y = 1 in let ¦x = 2 in x",
      "y",
      "let y = 1 in let ¦y = 2 in y",
    ),
    renames(
      ~name="constructor",
      "type T = ¦A + B in A",
      "C",
      "type T = ¦C + B in C",
    ),
    renames(
      ~name="caret inside a token is kept within the new name",
      "let abc = 1 in ab¦c",
      "xy",
      "let xy = 1 in x¦y",
    ),
    renames(
      ~name="caret inside a token falls back to before it",
      "let abc = 1 in a¦bc",
      "z",
      "let z = 1 in ¦z",
    ),
    renames(
      ~name="same name is a no-op",
      "let x = 1 in ¦x",
      "x",
      "let x = 1 in ¦x",
    ),
    renames(
      ~name="recursive function",
      "let ¦f = fun n -> if n == 0 then 0 else f(n - 1) in f(3)",
      "g",
      "let ¦g = fun n -> if n == 0 then 0 else g(n - 1) in g(3)",
    ),
    renames(
      ~name="constructor from a case pattern",
      "type T = A(Int) + B in case A(1) | ¦A(n) => n | B => 0 end",
      "C",
      "type T = C(Int) + B in case C(1) | ¦C(n) => n | B => 0 end",
    ),
    renames(
      ~name="type alias from an annotation",
      "type T = Int in let x : ¦T = 1 in x",
      "U",
      "type U = Int in let x : ¦U = 1 in x",
    ),
    renames(
      ~name="typfun type variable",
      "typfun ¦a -> fun (x : a) -> x",
      "b",
      "typfun ¦b -> fun (x : b) -> x",
    ),
    renames(
      ~name="poly type variable from the binder",
      "let f : poly ¦a -> a -> a = typfun a -> fun x -> x in f",
      "b",
      "let f : poly ¦b -> b -> b = typfun a -> fun x -> x in f",
    ),
    renames(
      ~name="poly type variable from a reference",
      "let f : poly a -> ¦a -> a = typfun a -> fun x -> x in f",
      "b",
      "let f : poly b -> ¦b -> b = typfun a -> fun x -> x in f",
    ),
    renames(
      ~name="variable bound by a forall proposition",
      "forall ¦n -> n == n",
      "m",
      "forall ¦m -> m == m",
    ),
    /* Errors already in the program don't block a rename: only new
       ones do. */
    renames(
      ~name="with an existing type error",
      "let ¦x = 1 in x + true",
      "y",
      "let ¦y = 1 in y + true",
    ),
    renames(
      ~name="with an existing free variable",
      "let ¦x = 1 in x + zz",
      "y",
      "let ¦y = 1 in y + zz",
    ),
    renames(
      ~name="with an existing bad application",
      "let ¦x = 1 in x(2)",
      "y",
      "let ¦y = 1 in y(2)",
    ),
    /* The parse/print round trip of a multihole moves the caret to after
       the token and prints the hole as ~, rename or not. */
    renames(
      ~name="with an existing multihole",
      "let x = 1 in ¦x + 1 2",
      "y",
      "let y = 1 in y¦ + 1 ~2",
    ),
    refuses(~name="free variable", "let x = 1 in ¦y", "z"),
    invalid_name(~name="not a name", "let x = 1 in ¦x + 2", "1"),
    invalid_name(~name="keyword", "let x = 1 in ¦x", "let"),
    invalid_name(~name="delimiter", "let x = 1 in ¦x", "then"),
    invalid_name(~name="two tokens", "let x = 1 in ¦x", "a b"),
    invalid_name(~name="empty", "let x = 1 in ¦x", ""),
    invalid_name(~name="variable to constructor", "let x = 1 in ¦x", "X"),
    invalid_name(
      ~name="variable to a bool literal",
      "let x = 1 in ¦x",
      "true",
    ),
    invalid_name(
      ~name="type alias to a base type from a reference",
      "type T = Int in let x : ¦T = 1 in x",
      "Int",
    ),
    invalid_name(
      ~name="unused binder to a bool literal",
      "let ¦x = 1 in 2",
      "true",
    ),
    invalid_name(
      ~name="unused binder to a constructor",
      "let ¦x = 1 in 2",
      "X",
    ),
    invalid_name(~name="unused binder to a wildcard", "let ¦x = 1 in 2", "_"),
    invalid_name(
      ~name="unused parameter to an int literal",
      "fun ¦x -> 2",
      "3",
    ),
    invalid_name(
      ~name="type alias to a base type",
      "type ¦T = Int in 1",
      "Int",
    ),
    invalid_name(
      ~name="constructor to a variable",
      "type T = ¦A + B in A",
      "a",
    ),
    refuses(
      ~name="new name captures an inner reference",
      "let ¦x = 1 in let y = 2 in x + y",
      "y",
    ),
    refuses(
      ~name="new name captures an outer reference",
      "let x = 1 in let ¦y = 2 in x + y",
      "x",
    ),
    /* A folded reference is not a tile the rename can relabel, so renaming
       only the visible occurrences would change the program's meaning. */
    test_case(
      "an occurrence is hidden in a fold",
      `Quick,
      () => {
        let folded =
          Test_Editing.perform(
            Test_Editing.parse_zipper("let x = 1 in §x + 1¦"),
            [Test_Editing.fold, Move(Start)] @ Test_Editing.mv_r(4),
          );
        check(
          result,
          "refused",
          Error(
            CantRename(
              "Some occurrences of this name are hidden (e.g. folded).",
            ),
          ),
          Test_Editing.perform_one(Rename("y"), folded)
          |> Result.map(~f=Test_Editing.printer),
        );
      },
    ),
    /* F14: the four programs of the finding, refused under the member rule. */
    refuses_mentioning(
      ~name="F14/1: signature item renamed to existing member of body",
      ~substring="signature { let x:Int }",
      "module M : { let x : Int } = { let x = 1; let y = 2 } in M.¦x",
      "y",
    ),
    refuses_mentioning(
      ~name="F14/1: signature item renamed to fresh name is also refused",
      ~substring="signature { let x:Int }",
      "module M : { let x : Int } = { let x = 1; let y = 2 } in M.¦x",
      "z",
    ),
    refuses_mentioning(
      ~name=
        "F14/2: parameter signature item renamed to existing member of arg",
      ~substring="signature { let x:Int }",
      "let f : { let x : Int } -> Int = fun m -> m.¦x in f({ let x = 1; let y = 2 })",
      "y",
    ),
    refuses_mentioning(
      ~name="F14/2: parameter signature item renamed to fresh name is refused",
      ~substring="signature { let x:Int }",
      "let f : { let x : Int } -> Int = fun m -> m.¦x in f({ let x = 1; let y = 2 })",
      "z",
    ),
    refuses(
      ~name=
        "F14/3: exported module member renamed to collide with earlier member",
      "let f : { let x : Int } -> Int = fun m -> m.x in module M = { let x = 1; let ¦y = 2 } in f(M)",
      "x",
    ),
    refuses(
      ~name="F14/3: member of module passed to function is refused",
      "let f : { let x : Int } -> Int = fun m -> m.x in module M = { let x = 1; let ¦y = 2 } in f(M)",
      "z",
    ),
    refuses_mentioning(
      ~name=
        "F14/4: signature type member renamed to existing type member of body",
      ~substring="signature { type T = Int }",
      "module M : { type T = Int } = { type T = Int; type U = Int } in let a : M.¦T = 1 in a",
      "U",
    ),
    refuses_mentioning(
      ~name="F14/4: signature type member renamed to fresh name is refused",
      ~substring="signature { type T = Int }",
      "module M : { type T = Int } = { type T = Int; type U = Int } in let a : M.¦T = 1 in a",
      "V",
    ),
    /* Clause 1: signature items are refused and name the signature. */
    refuses_mentioning(
      ~name="named signature item at projection names signature alias",
      ~substring="signature S",
      "type S = { let x : Int } in module M : S = { let x = 1; let y = 2 } in M.¦x",
      "z",
    ),
    refuses_mentioning(
      ~name="named signature item at declaration names signature alias",
      ~substring="signature S",
      "type S = { let ¦x : Int } in 0",
      "z",
    ),
    refuses_mentioning(
      ~name="signature type item at declaration names inline signature",
      ~substring="signature { type T = Int }",
      "module M : { type ¦T = Int } = { type T = Int } in 0",
      "U",
    ),
    refuses_mentioning(
      ~name="signature module item names signature",
      ~substring="signature {",
      "module M : { module N : { let x : Int } } = { module N = { let x = 1 } } in M.¦N.x",
      "P",
    ),
    refuses_mentioning(
      ~name="parameterized signature type item at projection names signature",
      ~substring="signature {",
      "module M : { type T(a); let x : T(Int) } = { type T(a) = [a]; let x : T(Int) = [1] } in let a : M.¦T(Int) = M.x in a",
      "V",
    ),
    /* Clause 2: unsigned module used only through projections keeps working. */
    renames(
      ~name="unsigned module member renamed from definition",
      "module M = { let ¦x = 1; let y = 2 } in M.x",
      "z",
      "module M = { let ¦z = 1; let y = 2 } in M.z",
    ),
    renames(
      ~name="unsigned module member renamed from projection",
      "module M = { let x = 1; let y = 2 } in M.¦x",
      "z",
      "module M = { let z = 1; let y = 2 } in M.¦z",
    ),
    renames(
      ~name="unsigned let-bound module member used only through projections",
      "let m = { let ¦x = 1; let y = 2 } in m.x",
      "z",
      "let m = { let ¦z = 1; let y = 2 } in m.z",
    ),
    renames(
      ~name="unsigned module type member used only through M.T",
      "module M = { type ¦T = Int; let x : T = 1 } in let a : M.T = M.x in a",
      "U",
      "module M = { type ¦U = Int; let x : U = 1 } in let a : M.U = M.x in a",
    ),
    renames(
      ~name="unsigned submodule member renamed through O.I.x",
      "module O = { module ¦I = { let x = 1 } } in O.I.x",
      "J",
      "module O = { module ¦J = { let x = 1 } } in O.J.x",
    ),
    renames(
      ~name="member of nested unsigned submodule renamed through O.I.x",
      "module O = { module I = { let ¦x = 1 } } in O.I.x",
      "z",
      "module O = { module I = { let ¦z = 1 } } in O.I.z",
    ),
    /* Clause 2 refusals: written signature or non-projection use. */
    refuses(
      ~name="body member of module with written signature is refused",
      "module M : { let x : Int } = { let ¦x = 1; let y = 2 } in M.x",
      "z",
    ),
    refuses(
      ~name=
        "body member of let-bound module with written signature is refused",
      "let m : { let x : Int } = { let ¦x = 1; let y = 2 } in m.x",
      "z",
    ),
    refuses(
      ~name="member of aliased module is refused",
      "module M = { let ¦x = 1; let y = 2 } in module N = M in M.x + N.x",
      "z",
    ),
    refuses(
      ~name="member of module returned whole is refused",
      "module M = { let ¦x = 1; let y = 2 } in M",
      "z",
    ),
    refuses(
      ~name="member of module used in conditional branch is refused",
      "module M1 = { let ¦x = 1 } in module M2 = { let x = 2 } in let m = if true then M1 else M2 in m.x",
      "z",
    ),
    refuses(
      ~name="member of nested submodule passed to function is refused",
      "module O = { module I = { let ¦x = 1 } } in let f : { let x : Int } -> Int = fun m -> m.x in f(O.I)",
      "z",
    ),
    refuses(
      ~name="member of unnamed module passed to function is refused",
      "let f = fun (m : ?) -> m.x in f({ let ¦x = 1; let y = 2 })",
      "z",
    ),
    /* Clause 3: collision with existing member of same module, or shadowing. */
    refuses(
      ~name="unsigned module member renamed to existing sibling",
      "module M = { let ¦x = 1; let y = 2 } in M.x",
      "y",
    ),
    refuses(
      ~name="unsigned module type member renamed to existing sibling",
      "module M = { type ¦T = Int; type U = Int } in let a : M.T = 1 in a",
      "U",
    ),
    refuses(
      ~name="unnamed directly projected module member collides with sibling",
      "({ let ¦x = 1; let y = 2 }).x",
      "y",
    ),
    refuses(
      ~name="shadowed earlier module item refused",
      "module M = { let ¦x = 1; let x = 2 } in M.x",
      "z",
    ),
    refuses(
      ~name="shadowing later module item refused",
      "module M = { let x = 1; let ¦x = 2 } in M.x",
      "z",
    ),
    /* Clause 4: unnamed modules and non-member bindings work as before. */
    renames(
      ~name="unnamed directly projected module member",
      "({ let ¦x = 1; let y = 2 }).x",
      "z",
      "({ let ¦z = 1; let y = 2 }).z",
    ),
    renames(
      ~name="top-level unnamed module member",
      "{ let ¦x = 1; let y = x + 1 }",
      "z",
      "{ let ¦z = 1; let y = z + 1 }",
    ),
    renames(
      ~name="function parameter inside signed module is not a member",
      "module M : { let f : Int -> Int } = { let f(¦a) = a + 1 } in M.f(1)",
      "b",
      "module M : { let f : Int -> Int } = { let f(¦b) = b + 1 } in M.f(1)",
    ),
    renames(
      ~name="local let inside module item is not a member",
      "let f : { let x : Int } -> Int = fun m -> m.x in module M = { let x = (let ¦a = 1 in a) } in f(M)",
      "b",
      "let f : { let x : Int } -> Int = fun m -> m.x in module M = { let x = (let ¦b = 1 in b) } in f(M)",
    ),
    renames(
      ~name="type parameter of module type item is not a member",
      "module M : { type T(a) = [a] } = { type T(¦a) = [a] } in 0",
      "b",
      "module M : { type T(a) = [a] } = { type T(¦b) = [b] } in 0",
    ),
    /* Stitched exercise cell: renaming a member of a module that hidden tests
       pass to a function (not just project) must be refused. */
    test_case(
      "exercise hidden test passes module to function",
      `Quick,
      () => {
        open Web;
        let model =
          exercise(
            ~prelude="let f = fun (m : ?) -> m.x in ¦0",
            ~impl="let m = { let ¦x = 1; let y = 2 } in m.y",
            ~student="¦0",
            ~hidden="f(m)¦",
          );
        switch (
          CodeExerciseMode.Update.update(
            ~settings=Settings.Model.init,
            ~schedule_action=(),
            Editor(YourImpl, MainEditor(Perform(Rename("z")))),
            model,
          )
        ) {
        | _updated => fail("Expected refusal across cells")
        | exception (Action.Failure.Exception(CantRename(reason))) =>
          check(
            string,
            "refusal message",
            "This change would affect another cell.",
            reason,
          )
        };
      },
    ),
  ]
  @ RenameLaw.law,
);
