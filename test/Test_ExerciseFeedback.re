open Alcotest;
open Language;
open Util;

let test_failure_messages = () => {
  let message = Web.EvalResult.View.test_failure_message(~subject="Tests");
  check(
    string,
    "timeout",
    Printf.sprintf(
      "Tests did not finish. Evaluation timed out after %d s.",
      Web.WorkerClient.eval_timeout_ms / 1000,
    ),
    message(Timeout),
  );
  check(
    string,
    "stack overflow",
    "Tests did not finish. Stack overflow.",
    message(StackOverflow),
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

let test_worker_stack_overflow = () => {
  let response: WorkerServer.ServerMessage.t =
    Result({
      request_id: 1,
      response: [("cell", WorkerServer.error_response(Stack_overflow))],
      eval_time: Core.Time_ns.Span.zero,
    });
  let received =
    response
    |> WorkerServer.Active.encode_response
    |> WorkerServer.Active.decode_response;
  switch (received) {
  | Result({ response: [("cell", Error(StackOverflow as err))], _ }) =>
    check(
      string,
      "evaluation error",
      "Stack overflow",
      Web.EvalResult.View.error_msg(err),
    );
    check(
      string,
      "hidden test error",
      "Hidden tests did not finish. Stack overflow.",
      Web.EvalResult.View.test_failure_message(~subject="Hidden tests", err),
    );
  | _ => fail("Expected the worker to return a typed stack overflow")
  };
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
    test_case(
      "Receive typed stack overflows from the worker",
      `Quick,
      test_worker_stack_overflow,
    ),
    test_case("Only grade settled results", `Quick, test_settled_results),
  ],
);
