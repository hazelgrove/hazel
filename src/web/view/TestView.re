open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;

module TestStatus = Language.TestStatus;
module TestMap = Language.TestMap;
module TestResults = Language.TestResults;

let test_bar_segment = (~inject_jump, (id, reports)) => {
  let status = reports |> TestMap.joint_status |> TestStatus.to_string;
  div(
    ~attrs=[clss(["segment", status]), Attr.on_click(_ => inject_jump(id))],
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
  div(
    ~attrs=[clss(["test-summary"])],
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

let replay_view =
    (
      ~globals: Globals.t,
      ~on_select,
      ~selection: option((int, option(list(Language.Exp.t)))),
      labels,
    ) =>
  switch (labels) {
  | [] => []
  | _ =>
    let option_view = (value, label, selected) =>
      option(
        ~attrs=
          [Attr.value(value)]
          @ (selected ? [Attr.create("selected", "selected")] : []),
        [text(label)],
      );
    let picker =
      select(
        ~attrs=[
          Attr.create("aria-label", "Inspect a failed test"),
          Attr.on_change((_, value) => on_select(int_of_string_opt(value))),
        ],
        [
          option_view("", "Inspect a failed test", Option.is_none(selection)),
          ...List.mapi(
               ~f=
                 (index, label) =>
                   option_view(
                     string_of_int(index),
                     label,
                     Option.exists(
                       ~f=((selected, _)) => selected == index,
                       selection,
                     ),
                   ),
               labels,
             ),
        ],
      );
    let result =
      switch (selection) {
      | None => []
      | Some((_, trace)) =>
        switch (Option.bind(trace, ~f=List.last)) {
        | None => [text("A replay is unavailable for this test run.")]
        | Some(exp) => [
            exp
            |> Haz3lcore.ExpToSegment.(
                 exp_to_segment(
                   ~settings=
                     Settings.of_core(~inline=false, globals.settings.core),
                 )
               )
            |> Haz3lcore.PrettySegment.prettify
            |> CodeViewable.view_segment(~globals),
          ]
        }
      };
    [div(~attrs=[Attr.class_("test-replay")], [picker, ...result])];
  };
