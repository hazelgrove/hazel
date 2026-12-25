open Alcotest;
open Haz3lcore;
open Poly;

let approx_eq = (a, b) => Float.abs(a -. b) < 0.01;

let score =
  testable(
    (ppf, (earned, max)) => Fmt.pf(ppf, "(%.1f, %.1f)", earned, max),
    ((e1, m1), (e2, m2)) => approx_eq(e1, e2) && approx_eq(m1, m2),
  );

let max_points_code = () => {
  let spec: Web.CodeExercise.spec =
    Web.CodeExercise.blank_spec(
      ~title="test",
      ~module_name="test",
      ~point_distribution={
        test_validation: 10,
        mutation_testing: 40,
        impl_grading: 50,
      },
      ~required_tests=0,
      ~provided_tests=0,
      ~num_wrong_impls=0,
    );
  check(
    int,
    "code max_points",
    100,
    Web.Exercise.max_points_of(Code(spec)),
  );
};

let max_points_derivation = () => {
  let spec =
    Web.DerivationExercise.blank_spec(~title="test", ~module_name="test");
  check(
    int,
    "derivation max_points",
    spec.max_points,
    Web.Exercise.max_points_of(Derivation(spec)),
  );
};

let max_points_theorem = () => {
  let spec =
    Web.TheoremExercise.blank_spec(~title="test", ~module_name="test");
  check(
    int,
    "theorem max_points",
    spec.max_points,
    Web.Exercise.max_points_of(Theorem(spec)),
  );
};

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
  let report = Web.GradeExercise.grade_theorem(spec, ());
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

/* Confirming points in Implementation Grading keeps stored hints when no
   hint inputs are rendered (e.g. evaluation pending or failed), and reads
   any hint input that is present. */
let impl_grading_confirm_without_hint_inputs = () => {
  module Js = Js_of_ocaml.Js;
  module H = Virtual_dom_test_helpers.Node_helpers;
  let globals =
    Web.Globals.Model.init(
      ~settings={
        ...Web.Settings.Model.init,
        instructor_mode: true,
      },
      (),
    );
  let syntax_report: Web.CodeGrading.SyntaxReport.t = {
    hinted_results: [],
    percentage: 0.0,
  };
  let report =
    Web.CodeGrading.ImplGradingReport.mk(
      ~hints=["first hint", "second hint"],
      ~test_results=None,
    );
  let updated = ref(None);
  let closed = ref(false);
  let view =
    Web.CodeGrading.ImplGradingReport.view(
      ~globals,
      ~editing_impl_grd_rep=true,
      ~signal_jump=_ => Virtual_dom.Vdom.Effect.Ignore,
      ~inject_set_editing_impl_grd_rep={
        Virtual_dom.Vdom.Effect.of_sync_fun(() => closed := true, ());
      },
      ~inject_update_impl_grd_rep=
        (points, hints) =>
          Virtual_dom.Vdom.Effect.of_sync_fun(
            () => updated := Some((points, hints)),
            (),
          ),
      ~select_textbox=Virtual_dom.Vdom.Effect.Ignore,
      ~eval_pending=false,
      ~report,
      ~syntax_report,
      ~max_points=10,
    )
    |> H.unsafe_convert_exn;
  let confirm = H.select_first_exn(view, ~selector=".edit-icon > .icon");
  let points_box =
    Js.Unsafe.obj([|
      ("tagName", Js.Unsafe.inject(Js.string("INPUT"))),
      ("reportValidity", Js.Unsafe.inject(Js.wrap_callback(() => Js._true))),
      ("value", Js.Unsafe.inject(Js.string("25"))),
      ("valueAsNumber", Js.Unsafe.inject(Js.number_of_float(25.))),
    |]);
  let text_box = (v: string) =>
    Js.Unsafe.obj([|
      ("tagName", Js.Unsafe.inject(Js.string("INPUT"))),
      ("value", Js.Unsafe.inject(Js.string(v))),
    |]);
  let with_elems = (elems: list((string, Js.Unsafe.any)), f) =>
    FakePage.with_props(
      FakePage.document(),
      [
        (
          "getElementById",
          Js.Unsafe.inject(
            Js.wrap_callback(id =>
              switch (
                List.Assoc.find(elems, ~equal=String.equal, Js.to_string(id))
              ) {
              | Some(el) => el
              | None => Js.Unsafe.inject(Js.null)
              }
            ),
          ),
        ),
      ],
      f,
    );
  /* No hint inputs on the page: keeps stored hints without raising. */
  with_elems([("impl-grd-point-max-input", points_box)], () =>
    H.trigger(confirm, ~event_name="onmousedown")
  );
  check(bool, "exits edit mode", true, closed^);
  check(
    option(pair(int, list(string))),
    "updates points and keeps stored hints",
    Some((25, ["first hint", "second hint"])),
    updated^,
  );
  /* Present hint input overrides stored hint; missing one keeps stored. */
  updated := None;
  closed := false;
  with_elems(
    [
      ("impl-grd-point-max-input", points_box),
      ("impl-hint-input-0", text_box("edited hint")),
    ],
    () =>
    H.trigger(confirm, ~event_name="onmousedown")
  );
  check(bool, "exits edit mode with hint input", true, closed^);
  check(
    option(pair(int, list(string))),
    "reads present hint input and keeps missing stored hint",
    Some((25, ["edited hint", "second hint"])),
    updated^,
  );
};

let tests = (
  "GradingReport",
  [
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
    test_case(
      "confirming impl grading points works with no hint inputs",
      `Quick,
      impl_grading_confirm_without_hint_inputs,
    ),
    test_case("max_points_of Code", `Quick, max_points_code),
    test_case("max_points_of Derivation", `Quick, max_points_derivation),
    test_case("max_points_of Theorem", `Quick, max_points_theorem),
    test_case("score_of_percent full", `Quick, score_of_percent_full),
    test_case("score_of_percent half", `Quick, score_of_percent_half),
    test_case("score_of_percent zero", `Quick, score_of_percent_zero),
    test_case("blank derivation grading", `Quick, drv_blank_grading),
    test_case("derivation all-or-nothing", `Quick, drv_all_or_nothing),
    test_case("blank theorem grading", `Quick, thm_blank_grading),
  ]
  @ documentation_drv_slide_full_credit_cases,
);
