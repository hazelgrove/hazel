open Alcotest;
open Language;
open Test_Evaluator_Prelude;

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

let update = (action, model) =>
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
          let model = update(InspectFailedTest(Some((id, 2))), model);
          let model = update(SelectTestReplayStep(1), model);
          check(
            option(dhexp_typ),
            "the first failure compares 5 with 3",
            Some(parse_exp("5 == 3")),
            displayed_expression(model),
          );
          let model = update(InspectFailedTest(Some((id, 3))), model);
          check(
            option(dhexp_typ),
            "switching runs starts at the failure",
            Some(parse_exp("false")),
            displayed_expression(model),
          );
          let model = update(SelectTestReplayStep(1), model);
          let model = update(SelectTestReplayStep(-1), model);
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
          let model = update(InspectFailedTest(Some((id, 1))), model);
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
