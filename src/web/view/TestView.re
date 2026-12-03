open Util;

[@deriving (show({with_path: false}), sexp, yojson)]
type replay = {
  steps: array(Language.Exp.t),
  step_index: int,
};

[@deriving (show({with_path: false}), sexp, yojson)]
type replay_key = (Id.t, int);

let equal_replay_key = ((test, run), (other_test, other_run)) =>
  Id.equal(test, other_test) && run == other_run;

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

let replay_controls = (~globals: Globals.t, ~on_step, replay: option(replay)) =>
  switch (replay) {
  | None => [text("A replay is unavailable for this test run.")]
  | Some({steps, step_index}) =>
    let last_index = Array.length(steps) - 1;
    let step_button = (label, target, disabled) =>
      button(
        ~attrs=[
          Attr.type_("button"),
          Attr.on_click(_ => on_step(target)),
          disabled ? Attr.disabled : Attr.empty,
        ],
        [text(label)],
      );
    [
      div([
        step_button("Step back", step_index - 1, step_index == 0),
        step_button("Step forward", step_index + 1, step_index == last_index),
      ]),
      div(
        ~attrs=[Attr.create("aria-live", "polite")],
        [
          text(sprintf("Step %d of %d", step_index + 1, last_index + 1)),
          steps[step_index]
          |> Haz3lcore.ExpToSegment.(
               exp_to_segment(
                 ~settings=
                   Settings.of_core(~inline=false, globals.settings.core),
               )
             )
          |> Haz3lcore.PrettySegment.prettify
          |> CodeViewable.view_segment(~globals),
        ],
      ),
    ];
  };

let go_to_test = on_click =>
  button(
    ~attrs=[Attr.type_("button"), Attr.on_click(on_click)],
    [text("Go to test")],
  );

let replay_view =
    (
      ~globals: Globals.t,
      ~on_select,
      ~on_step,
      ~on_jump,
      ~selection: option((replay_key, option(replay))),
      runs: list((replay_key, string)),
    ) =>
  switch (runs) {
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
          Attr.on_change((_, value) =>
            on_select(
              int_of_string_opt(value)
              |> Option.bind(~f=List.nth(runs, _))
              |> Option.map(~f=fst),
            )
          ),
        ],
        [
          option_view("", "Inspect a failed test", Option.is_none(selection)),
          ...List.mapi(
               ~f=
                 (index, (key, label)) =>
                   option_view(
                     string_of_int(index),
                     label,
                     Option.exists(
                       ~f=
                         ((selected, _)) => equal_replay_key(selected, key),
                       selection,
                     ),
                   ),
               runs,
             ),
        ],
      );
    let jump_button =
      OptUtil.Syntax.(
        let+ ((test_id, _), _) = selection;
        go_to_test(_ => on_jump(test_id))
      );
    let result =
      switch (selection) {
      | None => []
      | Some((_, replay)) => replay_controls(~globals, ~on_step, replay)
      };
    [
      div(
        ~attrs=[Attr.class_("test-replay")],
        [picker] @ Option.to_list(jump_button) @ result,
      ),
    ];
  };
