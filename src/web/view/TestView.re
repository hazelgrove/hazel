open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;

module TestStatus = Language.TestStatus;
module TestMap = Language.TestMap;
module TestResults = Language.TestResults;

let test_bar_segment = (~jump_attr, (id, reports)) => {
  let status = reports |> TestMap.joint_status |> TestStatus.to_string;
  div(~attrs=[clss(["segment", status]), jump_attr(id)], []);
};

let test_bar_with_links = (~jump_attr, ~test_results: TestResults.t) =>
  div(
    ~attrs=[Attr.class_("test-bar")],
    List.map(~f=test_bar_segment(~jump_attr), test_results.test_map),
  );

let test_bar = (~inject_jump, ~test_results) =>
  test_bar_with_links(
    ~jump_attr=id => Attr.on_click_js_of_ocaml(_ => inject_jump(id)),
    ~test_results,
  );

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
