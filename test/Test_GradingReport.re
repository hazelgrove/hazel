open Alcotest;
open Haz3lcore;
open Poly;

let approx_eq = (a, b) => Float.abs(a -. b) < 0.01;

let score =
  testable(
    (ppf, (earned, max)) => Fmt.pf(ppf, "(%.1f, %.1f)", earned, max),
    ((e1, m1), (e2, m2)) => approx_eq(e1, e2) && approx_eq(m1, m2),
  );

let score_of_percent_full = () => {
  check(
    score,
    "100% of 50 points",
    (50.0, 50.0),
    Web.Grading.score_of_percent(1.0, 50),
  );
};

let score_of_percent_half = () => {
  check(
    score,
    "50% of 40 points",
    (20.0, 40.0),
    Web.Grading.score_of_percent(0.5, 40),
  );
};

let score_of_percent_zero = () => {
  check(
    score,
    "0% of 10 points",
    (0.0, 10.0),
    Web.Grading.score_of_percent(0.0, 10),
  );
};

let drv_blank_grading = () => {
  let spec =
    Web.DerivationExercise.blank_spec(~title="test", ~module_name="test");
  let persistent: Web.DerivationExercise.persistent_state =
    Web.DerivationExercise.map(spec, z => PersistentZipper.persist(z));
  let report = Web.GradeExercise.grade_derivation(spec, persistent);
  let (earned, max) = report.overall;
  check(
    float(0.01),
    "blank derivation max points matches spec",
    float_of_int(spec.max_points),
    max,
  );
  check(
    float(0.01),
    "blank derivation earns 0 (all-or-nothing)",
    0.0,
    earned,
  );
};

let drv_all_or_nothing = () => {
  let spec =
    Web.DerivationExercise.blank_spec(~title="test", ~module_name="test");
  let max = float_of_int(spec.max_points);
  check(
    score,
    "empty verified tree scores 0",
    (0.0, max),
    Web.GradeExercise.score_of_verified_tree(spec, []),
  );
};

/* Each of the documentation-mode derivation slides is a fully completed
   derivation. Grading each as if it were an exercise submission should
   produce full credit (earned == max). If grading ever regresses or a
   slide's content drifts from being a valid proof, these tests will fail. */
let check_drv_slide_full_credit =
    (~name: string, spec: Web.DerivationExercise.spec, ()) => {
  let persistent: Web.DerivationExercise.persistent_state =
    Web.DerivationExercise.map(spec, z => PersistentZipper.persist(z));
  let report = Web.GradeExercise.grade_derivation(spec, persistent);
  let max = float_of_int(spec.max_points);
  check(score, name ++ " gets full credit", (max, max), report.overall);
};

let documentation_drv_slide_full_credit_cases =
  [
    (
      "Curried Function Derivation",
      Web.Ex_Curried_Function_Derivation.exercise,
    ),
    ("PairMap Derivation", Web.Ex_PairMap_Derivation.exercise),
    ("Shadowing and Closures", Web.Ex_Shadowing_And_Closures.exercise),
    (
      "Type Validation Derivation",
      Web.Ex_Type_Validation_Derivation.exercise,
    ),
    ("Conjunction Commutativity", Web.Ex_Conjunction_Commutativity.exercise),
  ]
  |> List.map(~f=((name, spec)) =>
       test_case(
         "doc slide full credit: " ++ name,
         `Quick,
         check_drv_slide_full_credit(~name, spec),
       )
     );

let thm_blank_grading = () => {
  let spec =
    Web.TheoremExercise.blank_spec(~title="test", ~module_name="test");
  let report =
    Web.TheoremExerciseMode.Model.(
      of_spec(spec) |> persist |> Web.GradeExercise.grade_theorem(spec)
    );
  let (earned, max) = report.overall;
  check(
    float(0.01),
    "theorem max matches spec",
    float_of_int(spec.max_points),
    max,
  );
  check(float(0.01), "theorem earned is 0 (manual grading)", 0.0, earned);
};

/* Stands in for the <input> holding [typed], which the browser reads as
   [number] and accepts or refuses. */
let number_box =
    (~accepted, typed: string, number: float)
    : Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.inputElement) =>
  Js_of_ocaml.Js.Unsafe.(
    coerce(
      obj([|
        (
          "reportValidity",
          inject(
            Js_of_ocaml.Js.wrap_callback(() => Js_of_ocaml.Js.bool(accepted)),
          ),
        ),
        ("value", inject(Js_of_ocaml.Js.string(typed))),
        ("valueAsNumber", inject(Js_of_ocaml.Js.number_of_float(number))),
      |]),
    )
  );

/* "1.0" and "1e2" reach us as the numbers 1 and 100. */
let grading_box_reads_browser_number = () => {
  let check_read = (~accepted=true, expected, typed, number) =>
    check(
      option(int),
      typed,
      expected,
      Web.CodeGrading.int_of_box(number_box(~accepted, typed, number)),
    );
  check_read(Some(1), "1.0", 1.0);
  check_read(Some(100), "1e2", 1e2);
  check_read(Some(3), "2.99999999", 2.99999999);
  check_read(Some(Int.max_value), "2147483647", 2147483647.);
  check_read(~accepted=false, None, "1.5", 1.5);
};

/* The browser has to be told the largest number we can hold, or it accepts
   a larger one without a message. */
let grading_box_has_largest_number = () => {
  let box =
    Web.CodeGrading.int_input(
      ~id="box",
      ~value=1,
      ~on_focus=Virtual_dom.Vdom.Effect.Ignore,
    )
    |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn;
  let max =
    switch (box) {
    | Element({ attributes, _ }) =>
      List.Assoc.find(attributes, ~equal=String.equal, "max")
    | Text(_)
    | Widget => None
    };
  check(option(string), "max", Some("2147483647"), max);
};

/* All three point editors can be open at once, and Confirm looks its box up
   by id, so no two may share one. */
let grading_boxes_have_distinct_ids = () => {
  let globals =
    Web.Globals.Model.init(
      ~settings={
        ...Web.Settings.Model.init,
        instructor_mode: true,
      },
      (),
    );
  let ignore = Virtual_dom.Vdom.Effect.Ignore;
  let syntax_report: Web.CodeGrading.SyntaxReport.t = {
    hinted_results: [],
    percentage: 0.0,
  };
  let panels = [
    Web.CodeGrading.TestValidationReport.view(
      ~globals,
      ~signal_jump=_ => ignore,
      ~signal_editing_test_val_rep=ignore,
      ~signal_update_test_val=(_, _) => ignore,
      ~signal_textbox_active=ignore,
      ~editing_test_val_rep=true,
      {
        test_results: None,
        required: 0,
        provided: 0,
      },
      1,
      1,
    ),
    Web.CodeGrading.MutationTestingReport.summary(
      ~globals,
      ~editing_mut_test_rep=true,
      ~inject_editing_mut_test_rep=ignore,
      ~inject_update_mut_test_rep=(_, _) => ignore,
      ~select_textbox=ignore,
      ~eval_pending=false,
      ~report={ results: [] },
      ~max_points=1,
    ),
    Web.CodeGrading.ImplGradingReport.view(
      ~globals,
      ~editing_impl_grd_rep=true,
      ~signal_jump=_ => ignore,
      ~inject_set_editing_impl_grd_rep=ignore,
      ~inject_update_impl_grd_rep=(_, _) => ignore,
      ~select_textbox=ignore,
      ~eval_pending=false,
      ~report={
        hints: [],
        test_results: None,
        hinted_results: [],
      },
      ~syntax_report,
      ~max_points=1,
    ),
  ];
  let ids =
    Virtual_dom.Vdom.Node.div(panels)
    |> Virtual_dom_test_helpers.Node_helpers.unsafe_convert_exn
    |> Virtual_dom_test_helpers.Node_helpers.select(~selector="input")
    |> List.filter_map(~f=(input: Virtual_dom_test_helpers.Node_helpers.t) =>
         switch (input) {
         | Element({ attributes, _ }) =>
           List.Assoc.find(attributes, ~equal=String.equal, "id")
         | Text(_)
         | Widget => None
         }
       );
  check(int, "boxes", 4, List.length(ids));
  check(
    list(string),
    "ids used twice",
    [],
    List.find_all_dups(ids, ~compare=String.compare),
  );
};

let recalculate = (~autoprobe_mode=AutoProbe.Off, ~is_edited, model) =>
  Web.CodeExerciseMode.Update.calculate(
    ~use_worker=false,
    ~settings=Language.CoreSettings.on,
    ~autoprobe_mode,
    ~is_edited,
    ~schedule_action=_ => (),
    model,
  );

let implementation_cells = (~placed=true, tests) => {
  open Web;
  let settings = Language.CoreSettings.on;
  let base =
    CodeExercise.blank_spec(
      ~title="t",
      ~module_name="t",
      ~point_distribution={
        test_validation: 1,
        mutation_testing: 1,
        impl_grading: 1,
      },
      ~required_tests=0,
      ~provided_tests=0,
      ~num_wrong_impls=0,
    );
  let parse = s =>
    PersistentZipper.parse_text(~source="test", ~root=Exp, s)
    |> Option.value_exn;
  let spec: CodeExercise.spec = {
    ...base,
    prelude: parse("let a = 41 in ?"),
    your_impl:
      placed
        ? parse("let f = fun x -> ^^probe(x + 1) in a + 1")
        : Test_Indication.(
            mk("let f = fun x -> x +¦ 1 in a + 1") |> perform(Zipper.init())
          ),
    your_tests: {
      ...base.your_tests,
      tests: parse(tests),
    },
  };
  CodeWithStatics.StaticsDebounce.force_on_next := true;
  CodeExerciseMode.Model.of_spec(~settings, ~instructor_mode=false, spec)
  |> recalculate(~is_edited=true);
};

module H = Virtual_dom_test_helpers.Node_helpers;

let shown_sample = impl =>
  Web.CellEditor.View.view(
    ~globals=Web.Globals.Model.init(),
    ~signal=_ => Ui_effect.Ignore,
    ~inject=_ => Ui_effect.Ignore,
    ~selected=Some(MainEditor),
    ~lines=false,
    ~cull=false,
    impl,
  )
  |> H.unsafe_convert_exn
  |> H.select_first_exn(~selector=".projector.probe .sample .value")
  |> Test_CursorInspector.text_content
  |> String.substr_replace_all(~pattern="\u{200B}", ~with_="")
  |> String.strip;

let number = (result: option(Language.Exp.t)) =>
  switch (result) {
  | Some({ term: Atom(Int(n)), _ }) => Util.Bigint.to_int_exn(n)
  /* Only an integer can satisfy the numeric assertion. Show the actual
     expression for every other result, including future forms. */
  | Some(other) => fail(Language.Exp.show(other))
  | None => fail("no result")
  };

let call_samples = (impl: Web.CellEditor.Model.t) => {
  let probe = List.hd_exn(Id.Map.keys(impl.editor.statics.probe_ids));
  Id.Map.find_exn(impl.editor.dynamics, probe)
  |> List.map(~f=(s: Language.Sample.t) => number(Some(s.value)));
};

/* Calls in the tests appear in probes without changing the implementation value. */
let implementation_result = () => {
  List.iter(
    [3, 7],
    ~f=n => {
      let { cells, _ }: Web.CodeExerciseMode.Model.t =
        implementation_cells(sprintf("f(%d)", n));
      check(
        int,
        "tests ran against the implementation",
        n + 1,
        number(Web.EvalResult.Model.get_value(cells.user_tests.result)),
      );
      check(
        int,
        "implementation value is independent of tests",
        42,
        number(Web.EvalResult.Model.get_value(cells.user_impl.result)),
      );
      check(
        string,
        "rendered student call",
        Int.to_string(n + 1),
        shown_sample(cells.user_impl),
      );
      check(
        list(int),
        "probe saw only the call made in student tests",
        [n + 1],
        call_samples(cells.user_impl),
      );
    },
  );
};

/* A test call uses the implementation binding until a test shadows it. */
let implementation_warnings = () => {
  let check_warnings = (model: Web.CodeExerciseMode.Model.t, expected) => {
    let statics = model.cells.user_impl.editor.statics;
    check(
      list(string),
      "unused implementation bindings",
      expected,
      Test_UnusedWarnings.unused_warnings(statics.info_map),
    );
    check(
      bool,
      "warning locations match the inspector",
      true,
      List.equal(
        Id.equal,
        Language.Statics.Map.warning_ids(statics.info_map),
        statics.warning_ids,
      ),
    );
  };
  let used = implementation_cells("f(3)");
  check_warnings(used, []);
  let tests = "let unused = 1 in let f = fun y -> y in f(3)";
  let editor =
    Editor.Model.mk(
      PersistentZipper.from_backup_text(tests, ~root=Exp),
      ~root=Exp,
    );
  let editors =
    Web.CodeExercise.put_main_editor(
      ~selection=YourTestsTesting,
      used.editors,
      editor,
    );
  Web.CodeWithStatics.StaticsDebounce.force_on_next := true;
  let edited =
    recalculate(
      ~is_edited=true,
      {
        ...used,
        editors,
      },
    );
  check_warnings(edited, ["f"]);
  let value = (cell: Web.CellEditor.Model.t) =>
    number(Web.EvalResult.Model.get_value(cell.result));
  check(int, "test called its local f", 3, value(edited.cells.user_tests));
  check(int, "implementation value", 42, value(edited.cells.user_impl));
};

let add_probe = model => {
  Web.(
    CodeExerciseMode.Update.update(
      ~settings=Settings.Model.init,
      ~schedule_action=_ => (),
      Editor(YourImpl, MainEditor(Perform(Probe(ToggleManual)))),
      model,
    ).
      model
    |> recalculate(~is_edited=false)
  );
};

/* A probe added after a call must display that call on the next calculation. */
let added_probe = () => {
  let probed = implementation_cells(~placed=false, "f(3)") |> add_probe;
  let impl = probed.cells.user_impl;
  check(
    int,
    "one probe placed",
    1,
    Id.Map.length(impl.editor.statics.probe_ids),
  );
  let probe = List.hd_exn(Id.Map.keys(impl.editor.statics.probe_ids));
  check(
    bool,
    "new probe got the call",
    true,
    Id.Map.mem(impl.editor.dynamics, probe),
  );
  check(
    string,
    "displayed sample from student tests",
    "4",
    shown_sample(impl),
  );
};

/* Reusing calls made before the probe was placed must preserve their
   order and multiplicity, even when two calls have the same argument. */
let late_samples =
  QuickAndSlow.law(
    ~quick=4,
    ~count=20,
    "late exercise probes see the same calls as fresh probes",
    QCheck.(pair(int_bound(9), int_bound(9))),
    ((a, b)) => {
      let tests = sprintf("f(%d); f(%d); f(%d)", a, a, b);
      let fresh = implementation_cells(tests).cells.user_impl;
      let late =
        add_probe(implementation_cells(~placed=false, tests)).cells.
          user_impl;
      let expected = [a + 1, a + 1, b + 1];
      call_samples(fresh) == expected
      && call_samples(late) == expected
      && number(Web.EvalResult.Model.get_value(late.result)) == 42;
    },
  );

/* A newly generated probe participates in the same calculation as a manual one. */
let automatic_probes = () => {
  let model = implementation_cells(~placed=false, "f(3)");
  let { cells, _ }: Web.CodeExerciseMode.Model.t =
    recalculate(~autoprobe_mode=All, ~is_edited=false, model);
  let ids = Id.Map.keys(cells.user_impl.editor.statics.probe_ids);
  check(bool, "automatic probes were placed", false, List.is_empty(ids));
  List.iter(ids, ~f=id =>
    check(
      bool,
      "tests capture an automatic probe",
      true,
      Id.Map.mem(cells.user_tests.editor.statics.probe_ids, id),
    )
  );
};

let tests = (
  "GradingReport",
  [
    test_case(
      "student uses in implementation warnings",
      `Quick,
      implementation_warnings,
    ),
    test_case("a probe added after evaluation", `Quick, added_probe),
    test_case("automatic exercise probes", `Quick, automatic_probes),
    test_case(
      "implementation and test results",
      `Quick,
      implementation_result,
    ),
    test_case(
      "a grading box reads the number as the browser does",
      `Quick,
      grading_box_reads_browser_number,
    ),
    test_case(
      "a grading box names the largest number",
      `Quick,
      grading_box_has_largest_number,
    ),
    test_case(
      "grading boxes have distinct ids",
      `Quick,
      grading_boxes_have_distinct_ids,
    ),
    test_case("score_of_percent full", `Quick, score_of_percent_full),
    test_case("score_of_percent half", `Quick, score_of_percent_half),
    test_case("score_of_percent zero", `Quick, score_of_percent_zero),
    test_case("blank derivation grading", `Quick, drv_blank_grading),
    test_case("derivation all-or-nothing", `Quick, drv_all_or_nothing),
    test_case("blank theorem grading", `Quick, thm_blank_grading),
  ]
  @ late_samples
  @ documentation_drv_slide_full_credit_cases,
);
