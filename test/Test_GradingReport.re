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

let instructor_globals = () =>
  Web.Globals.Model.init(
    ~settings={
      ...Web.Settings.Model.init,
      instructor_mode: true,
    },
    (),
  );

/* Confirm reads the draft after focus changes have redrawn the report. */
let draft_fields = () =>
  Test_HazelDOM.with_page(() => {
    module Node = Virtual_dom.Vdom.Node;
    module Js = Js_of_ocaml.Js;
    let globals = instructor_globals();
    let ignore = Virtual_dom.Vdom.Effect.Ignore;
    let check_field = (name, render, field, saved, draft) => {
      let value = el => Js.to_string(Js.Unsafe.get(field(el), "value"));
      let previous = render();
      let el = Node.to_dom_js_of_ocaml(previous);
      check(string, name ++ " saved", saved, value(el));
      Js.Unsafe.set(field(el), "value", Js.string(draft));
      let current = render();
      let next =
        Node.Patch.apply_js_of_ocaml(
          Node.Patch.create(~previous, ~current),
          el,
        );
      check(string, name ++ " survives redraw", draft, value(next));
      (current, next);
    };
    let child = (i, el) =>
      Js.Unsafe.get(Js.Unsafe.get(el, "childNodes"), i);
    let number = () =>
      Web.CodeGrading.int_input(~id="points", ~value=2, ~on_focus=ignore);
    Stdlib.ignore(check_field("points", number, Fn.id, "2", "7"));
    let mutation = () =>
      Web.CodeGrading.MutationTestingReport.individual_report(
        ~i=0,
        ~hint="mutant",
        ~status=Fail,
        ~editing_mut_test_rep=true,
        ~globals,
        ~select_textbox=ignore,
      );
    Stdlib.ignore(
      check_field("mutation hint", mutation, child(2), "mutant", "edited"),
    );
    let syntax = () =>
      Web.CodeGrading.SyntaxReport.individual_report(
        0,
        "rule",
        true,
        ~editing_syntax_rep=true,
        ~globals,
        ~select_textbox=ignore,
      );
    Stdlib.ignore(
      check_field("syntax hint", syntax, child(1), "rule", "edited"),
    );
    let row = id =>
      Web.CodeGrading.ImplGradingReport.individual_report(
        0,
        ~signal_jump=_ => ignore,
        ~hint="zero",
        ~status=Pass,
        (id, []),
        ~editing_impl_grd_rep=true,
        ~globals,
        ~select_textbox=ignore,
      );
    let id = Id.mk();
    let (previous, el) =
      check_field(
        "implementation hint",
        () => row(id),
        child(2),
        "zero",
        "draft",
      );
    let changed = Node.Patch.create(~previous, ~current=row(Id.mk()));
    let next = Node.Patch.apply_js_of_ocaml(changed, el);
    check(
      string,
      "another test has its own hint",
      "zero",
      Js.to_string(Js.Unsafe.get(child(2, next), "value")),
    );
  });

/* Switching exercises or changing the mutant count replaces the keyed
   container so unsaved drafts cannot leak onto another exercise or mutant. */
let draft_fields_reset_on_switch = () =>
  Test_HazelDOM.with_page(() => {
    module Node = Virtual_dom.Vdom.Node;
    module Js = Js_of_ocaml.Js;
    let globals = instructor_globals();
    let ignore = Virtual_dom.Vdom.Effect.Ignore;
    let rec find_inputs = el => {
      let tag =
        Js.Optdef.case(
          Js.Unsafe.get(el, "tagName"),
          () => "",
          t => String.lowercase(Js.to_string(t)),
        );
      let self = String.equal(tag, "input") ? [el] : [];
      let kids =
        Js.Optdef.case(
          Js.Unsafe.get(el, "childNodes"),
          () => [],
          arr => {
            let n: int = Js.Unsafe.get(arr, "length");
            List.init(n, ~f=i => Js.Unsafe.get(arr, i))
            |> List.concat_map(~f=find_inputs);
          },
        );
      self @ kids;
    };
    let values = el =>
      find_inputs(el)
      |> List.map(~f=inp => Js.to_string(Js.Unsafe.get(inp, "value")));
    let set_values = (el, drafts) =>
      List.iter2_exn(find_inputs(el), drafts, ~f=(inp, v) =>
        Js.Unsafe.set(inp, "value", Js.string(v))
      );
    let check_reset = (name, ~before, ~after, ~saved, ~drafts, ~expected) => {
      let previous = Node.div([before()]);
      let el = Node.to_dom_js_of_ocaml(previous);
      check(list(string), name ++ " saved", saved, values(el));
      set_values(el, drafts);
      let same = Node.div([before()]);
      let kept =
        Node.Patch.apply_js_of_ocaml(
          Node.Patch.create(~previous, ~current=same),
          el,
        );
      check(
        list(string),
        name ++ " keeps draft on redraw",
        drafts,
        values(kept),
      );
      let next_vdom = Node.div([after()]);
      let next =
        Node.Patch.apply_js_of_ocaml(
          Node.Patch.create(~previous=same, ~current=next_vdom),
          kept,
        );
      check(
        list(string),
        name ++ " resets draft on switch",
        expected,
        values(next),
      );
    };
    let ex1 = Id.mk();
    let ex2 = Id.mk();
    let test_val = exercise_id =>
      Web.CodeGrading.TestValidationReport.view(
        ~exercise_id,
        ~globals,
        ~signal_jump=_ => ignore,
        ~signal_editing_test_val_rep=ignore,
        ~signal_update_test_val=(_, _) => ignore,
        ~signal_textbox_active=ignore,
        ~editing_test_val_rep=true,
        {
          test_results: None,
          required: 2,
          provided: 0,
        },
        3,
        2,
      );
    check_reset(
      "TestValidationReport.view",
      ~before=() => test_val(ex1),
      ~after=() => test_val(ex2),
      ~saved=["3", "2"],
      ~drafts=["9", "8"],
      ~expected=["3", "2"],
    );
    let mut_view = exercise_id =>
      Web.CodeGrading.MutationTestingReport.view(
        ~exercise_id,
        ~globals,
        ~editing_mut_test_rep=true,
        ~inject_editing_mut_test_rep=ignore,
        ~inject_update_mut_test_rep=(_, _) => ignore,
        ~select_textbox=ignore,
        { results: [(Fail, "mutant")] },
        4,
      );
    check_reset(
      "MutationTestingReport.view",
      ~before=() => mut_view(ex1),
      ~after=() => mut_view(ex2),
      ~saved=["mutant", "4"],
      ~drafts=["edited", "9"],
      ~expected=["mutant", "4"],
    );
    let syntax_report: Web.CodeGrading.SyntaxReport.t = {
      hinted_results: [(true, "rule")],
      percentage: 1.0,
    };
    let syn_view = exercise_id =>
      Web.CodeGrading.SyntaxReport.view(
        ~exercise_id,
        ~globals,
        ~editing_syntax_rep=true,
        ~inject_set_editing_syntax_rep=ignore,
        ~inject_update_syntax_rep=_ => ignore,
        ~select_textbox=ignore,
        syntax_report,
      );
    check_reset(
      "SyntaxReport.view",
      ~before=() => syn_view(ex1),
      ~after=() => syn_view(ex2),
      ~saved=["rule"],
      ~drafts=["edited"],
      ~expected=["rule"],
    );
    /* Reuse the same test id across both exercises so only ~exercise_id
       causes ImplGradingReport.view to recreate the hint and points inputs. */
    let shared_test_id = Id.mk();
    let impl_report =
      Web.CodeGrading.ImplGradingReport.mk(
        ~hints=["zero"],
        ~test_results=
          Some(Language.TestResults.of_reports([(shared_test_id, [])])),
      );
    let impl_view = exercise_id =>
      Web.CodeGrading.ImplGradingReport.view(
        ~exercise_id,
        ~globals,
        ~editing_impl_grd_rep=true,
        ~signal_jump=_ => ignore,
        ~inject_set_editing_impl_grd_rep=ignore,
        ~inject_update_impl_grd_rep=(_, _) => ignore,
        ~select_textbox=ignore,
        ~eval_pending=false,
        ~report=impl_report,
        ~syntax_report,
        ~max_points=5,
      );
    check_reset(
      "ImplGradingReport.view",
      ~before=() => impl_view(ex1),
      ~after=() => impl_view(ex2),
      ~saved=["zero", "5"],
      ~drafts=["draft", "9"],
      ~expected=["zero", "5"],
    );
    let mut_rows = results =>
      Web.CodeGrading.MutationTestingReport.individual_reports(
        results,
        ~editing_mut_test_rep=true,
        ~globals,
        ~select_textbox=ignore,
      );
    check_reset(
      "MutationTestingReport.individual_reports",
      ~before=() => mut_rows([(Fail, "first"), (Pass, "second")]),
      ~after=() => mut_rows([(Pass, "second")]),
      ~saved=["first", "second"],
      ~drafts=["draft-first", "draft-second"],
      ~expected=["second"],
    );
  });

/* All three point editors can be open at once, and Confirm looks its box up
   by id, so no two may share one. */
let grading_boxes_have_distinct_ids = () => {
  let globals = instructor_globals();
  let ignore = Virtual_dom.Vdom.Effect.Ignore;
  let syntax_report: Web.CodeGrading.SyntaxReport.t = {
    hinted_results: [],
    percentage: 0.0,
  };
  let panels = [
    Web.CodeGrading.TestValidationReport.view(
      ~exercise_id=Id.mk(),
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
      ~exercise_id=Id.mk(),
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

let tests = (
  "GradingReport",
  [
    test_case("keep grading drafts with their fields", `Quick, draft_fields),
    test_case(
      "reset grading drafts when switching exercises or mutant count",
      `Quick,
      draft_fields_reset_on_switch,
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
  @ documentation_drv_slide_full_credit_cases,
);
