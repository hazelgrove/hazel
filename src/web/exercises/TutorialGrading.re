open Language;
open Virtual_dom.Vdom;
open Node;
open Tutorial;
open Poly;

include Grading;

module TestValidationReport = {
  type t = {
    test_results: option(TestResults.t),
    required: int,
    provided: int,
  };
};

module MutationTestingReport = {
  type t = {results: list((TestStatus.t, string))};
  // TODO move to separate module
};

module SyntaxReport = {
  type t = {
    hinted_results: list((bool, hint)),
    percentage,
  };
};

module ImplGradingReport = {
  type t = {
    hints: list(string),
    test_results: option(TestResults.t),
    hinted_results: list((TestStatus.t, string)),
  };

  let mk = (~hints: list(string), ~test_results: option(TestResults.t)): t => {
    let hinted_results =
      switch (test_results) {
      | Some(test_results) =>
        let statuses = test_results.statuses;
        Util.ListUtil.zip_defaults(
          statuses,
          hints,
          Language.TestStatus.Indet,
          "No hint available.",
        );

      | None =>
        Util.ListUtil.zip_defaults(
          [],
          hints,
          Language.TestStatus.Indet,
          "Tutorial configuration error: Hint without a test.",
        )
      };
    {
      hints,
      test_results,
      hinted_results,
    };
  };

  let total = (report: t) => List.length(report.hinted_results);
  let num_passed = (report: t) => {
    report.hinted_results
    |> List.filter(~f=((status, _)) => Poly.equal(status, TestStatus.Pass))
    |> List.length;
  };

  let percentage = (report: t): float => {
    let passed = float_of_int(num_passed(report));
    let total = float_of_int(total(report));
    if (Float.equal(total, 0.0)) {
      0.0; // Avoid division by zero
    } else {
      passed /. total; // Return percentage as a float
    };
  };

  let test_summary_str = (test_results: TestResults.t) => {
    TestResults.result_summary_str(
      ~n=test_results.total,
      ~p=test_results.failing,
      ~q=test_results.unfinished,
      ~n_str="test",
      ~ns_str="tests",
      ~p_str="failing",
      ~q_str="indeterminate",
      ~r_str="valid",
    );
  };

  let textual_summary = (report: t) => {
    switch (report.test_results) {
    | None => [Node.text("No test results")]
    | Some(test_results) => [
        {
          text(test_summary_str(test_results));
        },
      ]
    };
  };

  let individual_report = (i, ~signal_jump, ~hint: string, ~status, (id, _)) =>
    div(
      ~attrs=[
        Attr.classes(["test-report"]),
        Attr.on_click(_ => signal_jump(id)),
      ],
      [
        div(
          ~attrs=[
            Attr.classes([
              "test-id",
              "Test" ++ TestStatus.to_string(status),
            ]),
          ],
          /* NOTE: prints lexical index, not unique id */
          [text(string_of_int(i + 1))],
        ),
      ]
      @ [
        div(
          ~attrs=[
            Attr.classes([
              "test-hint",
              "test-instance",
              TestStatus.to_string(status),
            ]),
          ],
          [text(hint)],
        ),
      ],
    );

  let individual_reports = (~signal_jump, ~report) => {
    switch (report.test_results) {
    | Some(test_results)
        when
          List.length(test_results.test_map)
          == List.length(report.hinted_results) =>
      /* NOTE: This condition will be false when evaluation crashes,
       * for example due to a stack overflow, which may occur in normal operation  */
      div(
        report.hinted_results
        |> List.mapi(~f=(i, (status, hint)) =>
             individual_report(
               i,
               ~signal_jump,
               ~hint,
               ~status,
               List.nth_exn(test_results.test_map, i),
             )
           ),
      )
    | _ => div([])
    };
  };

  /* `report` must hold only settled results (see
     EvalResult.Model.settled_test_results): while the hidden tests run or
     after they fail to finish, it has none, and the summary says why. */
  let view =
      (
        ~signal_jump,
        ~eval_pending: bool,
        ~eval_error: option(ProgramResult.error),
        ~report: t,
        ~max_points: int,
      ) => {
    let score_summary =
      switch (eval_error) {
      | Some(err) => [
          text(
            EvalResult.View.test_failure_message(
              ~subject="Hidden tests",
              err,
            ),
          ),
        ]
      | None =>
        let score_node =
          eval_pending
            ? pending_score_view()
            : score_view(score_of_percent(percentage(report), max_points));
        [score_node] @ textual_summary(report);
      };
    CellCommon.panel(
      ~classes=["cell-item", "panel", "test-panel"],
      [
        CellCommon.caption("Hidden Tests"),
        individual_reports(~signal_jump, ~report),
      ],
      ~footer=
        Some(
          CellCommon.report_footer_view([
            div(
              ~attrs=[Attr.classes(["test-summary"])],
              [div(~attrs=[Attr.class_("test-text")], score_summary)]
              @ Option.to_list(
                  report.test_results
                  |> Option.map(~f=test_results =>
                       TestView.test_bar(
                         ~inject_jump=signal_jump,
                         ~test_results,
                       )
                     ),
                ),
            ),
          ]),
        ),
    );
  };
};

/* The face beside the slide's navigation buttons: whether the hidden tests
   are still running, could not finish, or finished passing or failing. */
let status_view =
    (result: ProgramResult.t('a), ~test_results: option(TestResults.t)) =>
  switch (result) {
  | ResultPending(_) =>
    div(
      ~attrs=[Attr.classes(["checkmark-grey", "pending"])],
      [text("🤔")],
    )
  | ResultFail(err) =>
    div(
      ~attrs=[
        Attr.class_("checkmark-container"),
        Attr.title(
          EvalResult.View.test_failure_message(~subject="Hidden tests", err),
        ),
      ],
      [div(~attrs=[Attr.class_("cross")], [text("✖")])],
    )
  | ResultOk(_) =>
    switch (test_results) {
    | Some({total, passing, _}) when total > 0 && total == passing =>
      div(
        ~attrs=[Attr.class_("checkmark-container")],
        [div(~attrs=[Attr.class_("checkmark")], [text("🤩")])],
      )
    | Some({total, _}) when total > 0 =>
      div(~attrs=[Attr.class_("checkmark-grey")], [text("🤔")])
    | Some(_)
    | None => div([])
    }
  };

module GradingReport = {
  type t = {impl_grading_report: ImplGradingReport.t};

  let mk = (eds: eds, ~stitched_tests: stitched(option(TestResults.t))) => {
    impl_grading_report:
      ImplGradingReport.mk(
        ~hints=eds.hidden_tests.hints,
        ~test_results=stitched_tests.hidden_tests,
      ),
  };
};
