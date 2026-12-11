open Alcotest;
open Language;
open Util;

let test_failure_messages = () => {
  let message = Web.EvalResult.View.test_failure_message(~subject="Tests");
  check(
    string,
    "timeout",
    "Tests did not finish. Evaluation timed out.",
    message(Timeout),
  );
  check(
    string,
    "stack overflow",
    "Tests did not finish. Stack overflow.",
    message(UnknownException(Exn.to_string(Stack_overflow))),
  );
  check(
    string,
    "hidden evaluation details stay hidden",
    "Tests did not finish.",
    message(EvaulatorError(InvalidBuiltin("internal detail"))),
  );
  check(
    string,
    "student implementation can show exception details",
    "Tests did not finish. Sample error",
    Web.EvalResult.View.test_failure_message(
      ~subject="Tests",
      ~show_details=true,
      UnknownException("Sample error"),
    ),
  );
};

let test_settled_results = () => {
  let dynamics: Dynamics.t = {
    probe_map: Sample.Map.empty,
    test_results: TestResults.mk_results(TestMap.empty),
    theorems: [],
  };
  let has_results = (result: ProgramResult.t(ProgramResult.inner)) => {
    let model: Web.EvalResult.Model.t = {
      ...Web.EvalResult.Model.init,
      result: Calc.NewValue(result),
      dynamics: Calc.Calculated(Some(dynamics)),
    };
    Option.is_some(Web.EvalResult.Model.settled_test_results(model));
  };
  check(
    bool,
    "ignore cached results after timeout",
    false,
    has_results(ResultFail(Timeout)),
  );
  check(
    bool,
    "ignore partial results while running",
    false,
    has_results(ResultPending(Evaluating)),
  );
  let result =
    switch (Haz3lcore.Parser.to_term("1", ~root=Exp)) {
    | Some(result) => result
    | None => fail("Failed to parse a literal")
    };
  check(
    bool,
    "show completed results",
    true,
    has_results(
      ResultOk({
        result,
        state: EvaluatorState.empty,
      }),
    ),
  );
};

let tests = (
  "ExerciseFeedback",
  [
    test_case("Format test failures", `Quick, test_failure_messages),
    test_case("Only grade settled results", `Quick, test_settled_results),
  ],
);
