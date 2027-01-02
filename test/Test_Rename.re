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
  ],
);
