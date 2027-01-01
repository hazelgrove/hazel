include (module type of Grading);
let int_input:
  (~id: string, ~value: int, ~on_focus: Virtual_dom.Vdom.Effect.t(unit)) =>
  Virtual_dom.Vdom.Node.t;
let int_of_box:
  Js_of_ocaml.Js.t(Js_of_ocaml.Dom_html.inputElement) => option(int);
module TestValidationReport: {
  type t = {
    test_results: option(Language.TestResults.t),
    required: int,
    provided: int,
  };
  let mk: (CodeExercise.eds, option(Language.TestResults.t)) => t;
  let percentage: t => percentage;
  let test_summary_str: Language.TestResults.t => string;
  let textual_summary: t => list(Virtual_dom.Vdom.Node.t);
  let view:
    (
      ~globals: Globals.t,
      ~signal_jump: Util.Id.t => Virtual_dom__.Effect.t(unit),
      ~signal_editing_test_val_rep: Virtual_dom.Vdom.Effect.t(unit),
      ~signal_update_test_val: (int, int) => Virtual_dom.Vdom.Effect.t(unit),
      ~signal_textbox_active: Virtual_dom__.Effect.t(unit),
      ~editing_test_val_rep: bool,
      ~eval_pending: bool=?,
      ~eval_error: option(Language.ProgramResult.error),
      t,
      int,
      int
    ) =>
    Virtual_dom.Vdom.Node.t;
};
module MutationTestingReport: {
  type t = {results: list((Language.TestStatus.t, CodeExercise.hint))};
  let hidden_bug_status:
    (option(Language.TestResults.t), option(Language.TestResults.t)) =>
    Language.TestStatus.t;
  let mk:
    (
      ~test_validation: option(Language.TestResults.t),
      ~hidden_bugs_state: list(CodeExercise.wrong_impl(Haz3lcore.Editor.t)),
      ~hidden_bugs: list(option(Language.TestResults.t))
    ) =>
    t;
  let percentage: t => percentage;
  let summary_str: (~total: int, ~found: int) => string;
  let summary_message:
    (
      ~globals: Globals.t,
      ~editing_mut_test_rep: bool,
      ~select_textbox: Virtual_dom__.Effect.t(unit),
      ~inject_editing_mut_test_rep: Virtual_dom.Vdom.Effect.t(unit),
      ~inject_update_mut_test_rep:
        (int, list('a)) => Virtual_dom.Vdom.Effect.t(unit),
      ~eval_pending: bool,
      ~score: (points, points),
      ~total: int,
      ~found: int,
      ~max_points: int
    ) =>
    Virtual_dom.Vdom.Node.t;
  let bar:
    (~inject: 'a, list((Language.TestStatus.t, 'b))) =>
    Virtual_dom.Vdom.Node.t;
  let summary:
    (
      ~globals: Globals.t,
      ~editing_mut_test_rep: bool,
      ~inject_editing_mut_test_rep: Virtual_dom.Vdom.Effect.t(unit),
      ~inject_update_mut_test_rep:
        (int, list('a)) => Virtual_dom.Vdom.Effect.t(unit),
      ~select_textbox: Virtual_dom__.Effect.t(unit),
      ~eval_pending: bool,
      ~report: t,
      ~max_points: int
    ) =>
    Virtual_dom.Vdom.Node.t;
  let individual_report:
    (
      ~i: int,
      ~hint: CodeExercise.hint,
      ~status: Language.TestStatus.t,
      ~editing_mut_test_rep: bool,
      ~globals: Globals.t,
      ~select_textbox: Virtual_dom__.Effect.t(unit)
    ) =>
    Virtual_dom.Vdom.Node.t;
  let individual_reports:
    (
      list((Language.TestStatus.t, CodeExercise.hint)),
      ~editing_mut_test_rep: bool,
      ~globals: Globals.t,
      ~select_textbox: Virtual_dom__.Effect.t(unit)
    ) =>
    Virtual_dom.Vdom.Node.t;
  let view:
    (
      ~globals: Globals.t,
      ~editing_mut_test_rep: bool,
      ~inject_editing_mut_test_rep: Virtual_dom.Vdom.Effect.t(unit),
      ~inject_update_mut_test_rep:
        (int, list('a)) => Virtual_dom.Vdom.Effect.t(unit),
      ~select_textbox: Virtual_dom__.Effect.t(unit),
      ~eval_pending: bool=?,
      ~eval_error: option(Language.ProgramResult.error),
      t,
      int
    ) =>
    Virtual_dom.Vdom.Node.t;
};
module SyntaxReport: {
  type t = {
    hinted_results: list((bool, CodeExercise.hint)),
    percentage,
  };
  let mk:
    (~your_impl: Haz3lcore.Editor.t, ~tests: CodeExercise.syntax_tests) => t;
  let individual_report:
    (
      int,
      CodeExercise.hint,
      bool,
      ~editing_syntax_rep: bool,
      ~globals: Globals.t,
      ~select_textbox: Virtual_dom__.Effect.t(unit)
    ) =>
    Virtual_dom.Vdom.Node.t;
  let individual_reports:
    (
      list((bool, CodeExercise.hint)),
      ~editing_syntax_rep: bool,
      ~globals: Globals.t,
      ~select_textbox: Virtual_dom__.Effect.t(unit)
    ) =>
    Virtual_dom.Vdom.Node.t;
  let view:
    (
      ~globals: Globals.t,
      ~editing_syntax_rep: bool,
      ~inject_set_editing_syntax_rep: Virtual_dom.Vdom.Effect.t(unit),
      ~inject_update_syntax_rep: list('a) => Virtual_dom.Vdom.Effect.t(unit),
      ~select_textbox: Virtual_dom__.Effect.t(unit),
      t
    ) =>
    Virtual_dom.Vdom.Node.t;
};
module ImplGradingReport: {
  type t = {
    hints: list(CodeExercise.hint),
    test_results: option(Language.TestResults.t),
    hinted_results: list((Language.TestStatus.t, CodeExercise.hint)),
  };
  let mk:
    (
      ~hints: list(CodeExercise.hint),
      ~test_results: option(Language.TestResults.t)
    ) =>
    t;
  let total: t => int;
  let num_passed: t => int;
  let percentage: (t, SyntaxReport.t) => percentage;
  let test_summary_str: Language.TestResults.t => string;
  let textual_summary: t => list(Virtual_dom.Vdom.Node.t);
  let individual_report:
    (
      int,
      ~signal_jump: 'a => Virtual_dom__.Effect.t(unit),
      ~hint: CodeExercise.hint,
      ~status: Language.TestStatus.t,
      ('a, 'b),
      ~editing_impl_grd_rep: bool,
      ~globals: Globals.t,
      ~select_textbox: Virtual_dom__.Effect.t(unit)
    ) =>
    Virtual_dom.Vdom.Node.t;
  let individual_reports:
    (
      ~signal_jump: Util.Id.t => Virtual_dom__.Effect.t(unit),
      ~report: t,
      ~editing_impl_grd_rep: bool,
      ~globals: Globals.t,
      ~select_textbox: Virtual_dom__.Effect.t(unit)
    ) =>
    Virtual_dom.Vdom.Node.t;
  let view:
    (
      ~globals: Globals.t,
      ~editing_impl_grd_rep: bool,
      ~signal_jump: Util.Id.t => Virtual_dom__.Effect.t(unit),
      ~inject_set_editing_impl_grd_rep: Virtual_dom.Vdom.Effect.t(unit),
      ~inject_update_impl_grd_rep:
        (int, list('a)) => Virtual_dom.Vdom.Effect.t(unit),
      ~select_textbox: Virtual_dom__.Effect.t(unit),
      ~eval_pending: bool,
      ~eval_error: option(Language.ProgramResult.error),
      ~report: t,
      ~syntax_report: SyntaxReport.t,
      ~max_points: int
    ) =>
    Virtual_dom.Vdom.Node.t;
};
module GradingReport: {
  type t = {
    point_distribution: CodeExercise.point_distribution,
    test_validation_report: TestValidationReport.t,
    mutation_testing_report: MutationTestingReport.t,
    syntax_report: SyntaxReport.t,
    impl_grading_report: ImplGradingReport.t,
  };
  let mk:
    (
      CodeExercise.eds,
      ~stitched_tests: CodeExercise.stitched(option(Language.TestResults.t))
    ) =>
    t;
  let overall_score: t => score;
  let view_overall_score: t => Virtual_dom.Vdom.Node.t;
};
