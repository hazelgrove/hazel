open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;

module TestStatus = Language.TestStatus;
module TestMap = Language.TestMap;
module TestResults = Language.TestResults;

/* A report can include tests from more than one cell. Only request a
   page jump if the current mode can select the test's editor. */
let jump_to_visible_test = (~globals: Globals.t, lookup, model, id) =>
  Option.is_some(lookup(~settings=globals.settings, id, model))
    ? globals.inject_global(JumpToTile(id)) : Ui_effect.Ignore;

let test_bar_segment = (~inject_jump, (id, reports)) => {
  let status = reports |> TestMap.joint_status |> TestStatus.to_string;
  div(
    ~attrs=[
      clss(["segment", status]),
      Attr.on_click_js_of_ocaml(_ => inject_jump(id)),
    ],
    [],
  );
};

let test_bar = (~inject_jump, ~test_results: TestResults.t) =>
  div(
    ~attrs=[Attr.class_("test-bar")],
    List.map(~f=test_bar_segment(~inject_jump), test_results.test_map),
  );

// result_summary_str and test_summary_str have been moved to haz3lcore/TestResults.re

let percent_view = (n: int, p: int): Node.t => {
  let percentage =
    n == 0 ? 100. : 100. *. float_of_int(p) /. float_of_int(n);
  div(
    ~attrs=[clss(["test-percent", n == p ? "all-pass" : "some-fail"])],
    [text(sprintf("%.0f%%", percentage))],
  );
};

let test_percentage = (test_results: TestResults.t): Node.t =>
  percent_view(test_results.total, test_results.passing);

let test_text = (test_results: TestResults.t): Node.t =>
  div(
    ~attrs=[Attr.class_("test-text")],
    [
      test_percentage(test_results),
      div([text(":")]),
      text(TestResults.test_summary_str(test_results)),
    ],
  );

let test_summary = (~inject_jump, ~test_results: option(TestResults.t)) => {
  div_c(
    "test-summary",
    {
      switch (test_results) {
      | None => [Node.text("No test results available.")]
      | Some(test_results) => [
          test_text(test_results),
          test_bar(~inject_jump, ~test_results),
        ]
      };
    },
  );
};
