open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Haz3lcore;

module Cell = Web.CellEditor;
let calculate =
    (~settings=CoreSettings.on, ~edited=false, ~test_drawers=true, cell) =>
  Cell.Update.calculate(
    ~settings,
    ~queue_worker=None,
    ~is_edited=edited,
    ~test_drawers,
    ~stitch=x => x,
    cell,
  );

let run = (~settings=CoreSettings.on, ~test_drawers=true, src) =>
  switch (Parser.to_zipper(~root=Exp, src)) {
  | None => fail("Could not parse " ++ src)
  | Some(z) =>
    Editor.Model.mk(~root=Exp, z)
    |> Cell.Model.mk
    |> calculate(~settings, ~edited=true, ~test_drawers)
  };

let act = (~settings=CoreSettings.on, ~edited=false, a, cell) => {
  let web_settings = {
    ...Web.Settings.Model.init,
    core: settings,
  };
  Cell.Update.update(~settings=web_settings, a, cell).model
  |> calculate(~settings, ~edited);
};

let zipper = (cell: Cell.Model.t) => cell.editor.editor.state.zipper;
let drawers = cell => zipper(cell).refractors.multis.ephemerals;
let samples = (cell: Cell.Model.t) =>
  switch (Id.Map.to_alist(drawers(cell))) {
  | [(id, entry)] when entry.test_drawer =>
    check(
      bool,
      "the automatic drawer isn't an evaluation target",
      false,
      Id.Map.mem(CachedStatics.probe_ids_of_zipper(zipper(cell)), id),
    );
    Id.Map.find_exn(cell.editor.dynamics, id);
  | _ => fail("Expected one automatic test drawer")
  };

let show = (~settings=CoreSettings.on, sample, cell) =>
  act(
    ~settings,
    MainEditor(Perform(Probe(ShowSteps(Sample.ref_of_sample(sample))))),
    cell,
  );

let stepper = (cell: Cell.Model.t) =>
  switch (cell.result.probe_steps) {
  | Some(ps) => ps.stepper
  | None => fail("No stepper for the selected failure")
  };

let rec last = (m: Web.StepperBase.step_model) =>
  switch (m.next_step) {
  | None => Util.Calc.get_saved_exc(~print="current step", m.expr)
  | Some(next) => last(next)
  };
let expect = (source, cell) =>
  check(dhexp_typ, source, parse_exp(source), last(stepper(cell).root));

let forward = (~settings=CoreSettings.on, cell) => {
  let rec at_end =
          (m: Web.StepperBase.step_model): Web.StepperBase.step_action =>
    switch (m.next_step) {
    | None => StepForward(0)
    | Some(next) => NextStep(at_end(next))
    };
  act(
    ~settings,
    ResultAction(ProbeStepperAction(at_end(stepper(cell).root))),
    cell,
  );
};

let back = cell =>
  switch (Web.StepperView.Update.undo(stepper(cell))) {
  | Some(a) => act(ResultAction(ProbeStepperAction(a)), cell)
  | None => fail("Expected a step to undo")
  };

let replay = () => {
  let cell =
    run(
      {|let check = fun x -> test x + 1 == 3 end in
                   check(2); check(4); check(5); ()|},
    );
  switch (samples(cell)) {
  | [a, b] =>
    let first = show(a, cell);
    check(
      bool,
      "the stepper reserves space below the test",
      true,
      !Id.Map.is_empty(first.editor.editor.syntax.refractor_rows),
    );
    expect("4 + 1 == 3", first);
    let middle = forward(first);
    expect("5 == 3", middle);
    let result = forward(middle);
    expect("false", result);
    expect("5 == 3", back(result));
    expect("4 + 1 == 3", back(back(result)));
    let second = show(b, result);
    expect("5 + 1 == 3", second);
    expect("6 == 3", forward(second));
    let closed = act(MainEditor(Perform(Probe(HideSteps))), second);
    check(
      bool,
      "close returns to samples",
      true,
      Option.is_none(closed.result.probe_steps),
    );
    check(int, "both samples remain", 2, List.length(samples(closed)));
  | _ => fail("Expected only runs two and three")
  };
};

let named_function = () => {
  let cell = run("let f = fun x -> x + 1 in test f(2) == 5 end");
  let start = show(List.hd_exn(samples(cell)), cell);
  expect("f(2) == 5", start);
  let applied = start |> forward |> forward;
  expect("2 + 1 == 5", applied);
  expect("false", applied |> forward |> forward);
  let shadowed =
    run(
      {|let string_length = fun s -> 9 in test string_length("a") == 1 end|},
    );
  let start = show(List.hd_exn(samples(shadowed)), shadowed);
  expect({|string_length("a") == 1|}, start);
  expect("9 == 1", start |> forward |> forward);
};

let step_visibility = () => {
  let settings = CoreSettings.on;
  let count_clicks = (settings, src) => {
    let cell = run(~settings, src);
    let start = show(~settings, List.hd_exn(samples(cell)), cell);
    let rec until_false = (remaining, cell) =>
      switch (last(stepper(cell).root).term) {
      | Atom(Bool(false)) => 50 - remaining
      | _ when remaining > 0 =>
        until_false(remaining - 1, forward(~settings, cell))
      | _ => fail("Replay didn't reach false")
      };
    until_false(50, start);
  };
  List.iter(
    [
      (
        "let f : Int -> Int = fun x -> x + 1 in test f(2) == 4 end",
        {
          ...settings.evaluation,
          show_ascription_steps: true,
        },
      ),
      (
        "let f = fun n -> if n == 0 then 0 else 1 + f(n - 1) in test f(2) == 1 end",
        {
          ...settings.evaluation,
          show_fixpoints: true,
        },
      ),
    ],
    ~f=((src, evaluation)) =>
    check(
      bool,
      "showing internal steps takes more clicks",
      true,
      count_clicks(
        {
          ...settings,
          evaluation,
        },
        src,
      )
      > count_clicks(settings, src),
    )
  );
};

let edit_to_pass = () => {
  let cell = run({|hint "Try again" test 2 + 2 == 5 end|});
  let open_cell = show(List.hd_exn(samples(cell)), cell);
  expect("2 + 2 == 5", open_cell);
  let check_hint = () =>
    switch (Util.Calc.get_value(open_cell.result.result)) {
    | ResultOk({state, _}) =>
      check(
        list(string),
        "the test report retains the hint",
        ["Try again"],
        EvaluatorState.get_tests(state) |> TestMap.hints,
      )
    | _ => fail("Expected completed test results")
    };
  check_hint();
  let passed =
    open_cell
    |> act(MainEditor(Perform(Select(All))))
    |> act(~edited=true, MainEditor(Perform(Paste("test 2 + 2 == 4 end"))));
  check(
    int,
    "the failed sample disappears",
    0,
    Id.Map.length(drawers(passed)),
  );
  check(
    bool,
    "the stepper closes",
    true,
    Option.is_none(passed.result.probe_steps),
  );
};

let placement = () => {
  List.iter(["test true end", "test ? end"], ~f=src =>
    check(int, src, 0, Id.Map.length(drawers(run(src))))
  );
  let example = run(~test_drawers=false, "test false end");
  check(int, "read-only example", 0, Id.Map.length(drawers(example)));
  let same_line = run("test 1 == 2 end; test 4 == 7 end; ()");
  check(
    int,
    "two independent predicates",
    2,
    Id.Map.length(drawers(same_line)),
  );
  check(
    bool,
    "no overlapping drawers before Show steps",
    true,
    Id.Map.is_empty(same_line.editor.editor.syntax.refractor_rows),
  );
  let manual = run("test ^^probe(1 == 2) end");
  check(
    int,
    "keep the user's probe",
    1,
    List.length(zipper(manual).refractors.manuals),
  );
  check(int, "no second drawer", 0, Id.Map.length(drawers(manual)));
};

module EvalResult = Web.EvalResult;

let evaluate = (source, model) =>
  EvalResult.Update.calculate(
    ~settings=CoreSettings.on,
    ~queue_worker=None,
    ~is_edited=true,
    Haz3lcore.CachedStatics.{
      ...empty,
      elaborated: parse_exp(source) |> elaborate,
    },
    model,
  );

let update_legacy = (action, model) =>
  EvalResult.Update.update(~settings=Web.Settings.Model.init, action, model).
    model;

let displayed_expression = (model: EvalResult.Model.t) =>
  switch (model.test_replay) {
  | Some((_, Some({steps, step_index}))) => Some(steps[step_index])
  | _ => None
  };

let tests = (
  "FailedTestReplay",
  [
    test_case("Step and undo distinct failed runs", `Quick, replay),
    test_case(
      "Resolve a named function in the drawer",
      `Quick,
      named_function,
    ),
    test_case(
      "Respect ascription and fixpoint visibility",
      `Quick,
      step_visibility,
    ),
    test_case(
      "Keep hinted-test reports and clear replay on edit",
      `Quick,
      edit_to_pass,
    ),
    test_case("Only place a drawer where needed", `Quick, placement),
    test_case(
      "Inspect the selected failed run",
      `Quick,
      () => {
        let model =
          evaluate(
            {|let check = fun x -> test x + 1 == 3 end in
            check(2); check(4); check(5); ()|},
            EvalResult.Model.init,
          );
        switch (EvalResult.Model.failed_tests(model)) {
        | [{id, runs: [(2, _), (3, _)], _}] =>
          let model =
            update_legacy(InspectFailedTest(Some((id, 2))), model);
          let model = update_legacy(SelectTestReplayStep(1), model);
          check(
            option(dhexp_typ),
            "the first failure compares 5 with 3",
            Some(parse_exp("5 == 3")),
            displayed_expression(model),
          );
          let model =
            update_legacy(InspectFailedTest(Some((id, 3))), model);
          check(
            option(dhexp_typ),
            "switching runs starts at the failure",
            Some(parse_exp("false")),
            displayed_expression(model),
          );
          let model = update_legacy(SelectTestReplayStep(1), model);
          let model = update_legacy(SelectTestReplayStep(-1), model);
          check(
            option(dhexp_typ),
            "an out-of-range step leaves the second comparison intact",
            Some(parse_exp("6 == 3")),
            displayed_expression(model),
          );
        | _ => fail("Expected one source test with failures in runs 2 and 3")
        };
      },
    ),
    test_case(
      "A new evaluation clears the replay",
      `Quick,
      () => {
        let model = evaluate("test 2 + 2 == 5 end", EvalResult.Model.init);
        switch (EvalResult.Model.failed_tests(model)) {
        | [{id, runs: [(1, _)], _}] =>
          let model =
            update_legacy(InspectFailedTest(Some((id, 1))), model);
          check(
            option(dhexp_typ),
            "replay was open before editing",
            Some(parse_exp("false")),
            displayed_expression(model),
          );
          let model = evaluate("test 2 + 2 == 4 end", model);
          check(
            int,
            "the failure disappears",
            0,
            List.length(EvalResult.Model.failed_tests(model)),
          );
          check(
            bool,
            "the selection clears",
            true,
            Option.is_none(model.test_replay),
          );
        | _ => fail("Expected one failure before editing")
        };
      },
    ),
  ],
);
