/* What a tutorial task slide shows about its hidden tests, as rendered: the
   face beside the navigation buttons and the Hidden Tests report. */

open Alcotest;
open Language;
open Util;
open Web;
module H = Virtual_dom_test_helpers.Node_helpers;

/* A task slide whose solution passes all of its hidden tests. Lazy so
   listing the tests parses no tutorial lesson. */
let spec =
  lazy(
    List.find_map_exn(
      TutorialSettings.lessons,
      ~f=(lesson: TutorialText.lesson) => {
        let spec = Lazy.force(lesson.spec);
        spec.show_report && Option.is_some(spec.solution)
          ? Some(spec) : None;
      },
    )
  );
let passing_results =
  lazy({
    let spec = Lazy.force(spec);
    Test_Tutorial.test_results_with(spec, Option.value_exn(spec.solution));
  });
/* The slide's starter code, which fails some of those tests. */
let failing_results =
  lazy({
    let spec = Lazy.force(spec);
    Test_Tutorial.test_results_with(spec, spec.your_impl);
  });

/* The slide as rendered, with its report open, after the hidden tests ended
   in `result`. Their cached results are `test_results` (by default the
   passing ones from an earlier run, which must not be shown once a later
   run fails to finish). */
let render =
    (~test_results=?, result: ProgramResult.t(ProgramResult.inner)): H.t => {
  let spec = Lazy.force(spec);
  let test_results =
    Option.value(test_results, ~default=Lazy.force(passing_results));
  /* Statics are calculated here; the evaluation is stubbed below instead of
     being sent to the worker. */
  let settings = {
    ...CoreSettings.on,
    dynamics: false,
  };
  let model =
    TutorialMode.Model.of_spec(~settings, ~instructor_mode=false, spec)
    |> TutorialMode.Update.calculate(
         ~settings, ~autoprobe_mode=Off, ~is_edited=false, ~schedule_action=_ =>
         ()
       );
  let hidden_tests: CellEditor.Model.t = {
    ...model.cells.hidden_tests,
    result: {
      ...model.cells.hidden_tests.result,
      cached_settings: Calc.Calculated(CoreSettings.on),
      result: Calc.NewValue(result),
      dynamics:
        Calc.Calculated(
          Some({
            probe_map: Sample.Map.empty,
            test_results,
            theorems: [],
          }),
        ),
    },
  };
  let model: TutorialMode.Model.t = {
    ...model,
    editors: {
      ...model.editors,
      show_report: true,
    },
    cells: {
      ...model.cells,
      hidden_tests,
    },
  };
  H.unsafe_convert_exn(
    Virtual_dom.Vdom.Node.div(
      TutorialMode.View.view(
        ~globals=Globals.Model.init(),
        ~signal=_ => Ui_effect.Ignore,
        ~inject=_ => Ui_effect.Ignore,
        ~inject_explainthis=_ => Ui_effect.Ignore,
        ~selection=None,
        ~is_first=false,
        ~is_last=false,
        model,
      ),
    ),
  );
};

let face = (view: H.t): string =>
  switch (
    List.filter(["cross", "checkmark", "checkmark-grey"], ~f=cls =>
      Option.is_some(H.select_first(view, ~selector="." ++ cls))
    )
  ) {
  | [cls] => cls
  | [] => "none"
  | classes => String.concat(~sep=" and ", classes)
  };

/* The face's tooltip, if any. */
let face_title = (view: H.t): option(string) =>
  switch (H.select_first(view, ~selector=".checkmark-container")) {
  | Some(Element({ attributes, _ })) =>
    List.Assoc.find(attributes, ~equal=String.equal, "title")
  | Some(Text(_) | Widget)
  | None => None
  };

/* The kind of the report's score (`pending`, `all-pass` or `some-fail`)
   and its text. */
let report_score = (view: H.t): (string, string) => {
  let score =
    H.select_first_exn(view, ~selector=".cell-report .test-percent");
  let kind =
    List.filter(["pending", "all-pass", "some-fail"], ~f=cls =>
      H.has_class(score, ~cls)
    )
    |> String.concat(~sep=" and ");
  (kind, H.inner_text(score) |> String.strip);
};

let report_summary = (view: H.t): string =>
  H.select_first_exn(view, ~selector=".cell-report .test-text")
  |> H.inner_text
  |> String.strip;

let individual_reports = (view: H.t): int =>
  List.length(H.select(view, ~selector=".test-panel .test-report"));

let unfinished = (err: ProgramResult.error, ~summary: string, ()) => {
  let view = render(ResultFail(err));
  check(string, "face", "cross", face(view));
  check(option(string), "face tooltip", Some(summary), face_title(view));
  check(string, "report summary", summary, report_summary(view));
  check(int, "stale per-test reports", 0, individual_reports(view));
};

let ok: ProgramResult.t(ProgramResult.inner) =
  ResultOk({
    result: Haz3lcore.Parser.to_term("1", ~root=Exp) |> Option.value_exn,
    state: EvaluatorState.empty,
  });

let finished = () => {
  let view = render(ok);
  check(string, "face", "checkmark", face(view));
  check(
    pair(string, string),
    "report score",
    ("all-pass", "1.0 / 1.0 pts"),
    report_score(view),
  );
  check(
    int,
    "per-test reports",
    Lazy.force(passing_results).total,
    individual_reports(view),
  );
};

let finished_failing = () => {
  let failing_results = Lazy.force(failing_results);
  check(
    bool,
    "starter code fails some hidden tests",
    true,
    failing_results.total > failing_results.passing,
  );
  let view = render(~test_results=failing_results, ok);
  check(string, "face", "checkmark-grey", face(view));
  check(
    bool,
    "face is not pending",
    false,
    Option.is_some(
      H.select_first(view, ~selector=".checkmark-grey.pending"),
    ),
  );
  check(string, "report score", "some-fail", fst(report_score(view)));
  check(
    int,
    "per-test reports",
    failing_results.total,
    individual_reports(view),
  );
};

let pending = () => {
  let view = render(ResultPending(Evaluating));
  check(string, "face", "checkmark-grey", face(view));
  check(
    bool,
    "face is pending",
    true,
    Option.is_some(
      H.select_first(view, ~selector=".checkmark-grey.pending"),
    ),
  );
  check(
    pair(string, string),
    "report score",
    ("pending", "…"),
    report_score(view),
  );
  check(
    string,
    "report summary",
    "… Hidden tests running…",
    report_summary(view),
  );
  check(int, "partial per-test reports", 0, individual_reports(view));
};

let tests = (
  "TutorialFeedback",
  [
    test_case(
      "Stack overflow in hidden tests",
      `Quick,
      unfinished(
        StackOverflow,
        ~summary="Hidden tests did not finish. Stack overflow.",
      ),
    ),
    test_case(
      "Timeout in hidden tests",
      `Quick,
      unfinished(
        Timeout,
        ~summary=
          Printf.sprintf(
            "Hidden tests did not finish. Evaluation timed out after %d s.",
            Web.WorkerClient.eval_timeout_ms / 1000,
          ),
      ),
    ),
    test_case(
      "Evaluator error in hidden tests",
      `Quick,
      unfinished(
        EvaulatorError(InvalidBuiltin("internal detail")),
        ~summary="Hidden tests did not finish.",
      ),
    ),
    test_case("Hidden tests running", `Quick, pending),
    test_case("Hidden tests finished", `Quick, finished),
    test_case(
      "Hidden tests finished with failures",
      `Quick,
      finished_failing,
    ),
  ],
);
