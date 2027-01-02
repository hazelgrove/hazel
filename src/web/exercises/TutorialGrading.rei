include (module type of Grading);
module TestValidationReport: {
  type t = {
    test_results: option(Language.TestResults.t),
    required: int,
    provided: int,
  };
};
module MutationTestingReport: {
  type t = {results: list((Language.TestStatus.t, string))};
};
module SyntaxReport: {
  type t = {
    hinted_results: list((bool, Tutorial.hint)),
    percentage,
  };
};
module ImplGradingReport: {
  type t = {
    hints: list(string),
    test_results: option(Language.TestResults.t),
    hinted_results: list((Language.TestStatus.t, string)),
  };
  let mk:
    (~hints: list(string), ~test_results: option(Language.TestResults.t)) =>
    t;
  let total: t => int;
  let num_passed: t => int;
  let percentage: t => float;
  let test_summary_str: Language.TestResults.t => string;
  let textual_summary: t => list(Virtual_dom.Vdom.Node.t);
  let individual_report:
    (
      int,
      ~signal_jump: 'a => Virtual_dom__.Effect.t(unit),
      ~hint: string,
      ~status: Language.TestStatus.t,
      ('a, 'b)
    ) =>
    Virtual_dom.Vdom.Node.t;
  let individual_reports:
    (~signal_jump: Util.Id.t => Virtual_dom__.Effect.t(unit), ~report: t) =>
    Virtual_dom.Vdom.Node.t;
  let view:
    (
      ~signal_jump: Util.Id.t => Virtual_dom__.Effect.t(unit),
      ~eval_pending: bool,
      ~eval_error: option(Language.ProgramResult.error),
      ~report: t,
      ~max_points: int
    ) =>
    Virtual_dom.Vdom.Node.t;
};
let status_view:
  (
    Language.ProgramResult.t('a),
    ~test_results: option(Language.TestResults.t)
  ) =>
  Virtual_dom.Vdom.Node.t;
module GradingReport: {
  type t = {impl_grading_report: ImplGradingReport.t};
  let mk:
    (
      Tutorial.eds,
      ~stitched_tests: Tutorial.stitched(option(Language.TestResults.t))
    ) =>
    t;
};
