/* The result bar under a cell, as rendered for a failed evaluation. */

open Alcotest;
module H = Virtual_dom_test_helpers.Node_helpers;

let bar = (result): H.t =>
  Virtual_dom.Vdom.Node.div(
    Web.EvalResult.View.result_bar(~code_view=() => None, result),
  )
  |> H.unsafe_convert_exn;

let has_status = node =>
  String.is_substring(H.inner_text(node), ~substring="≡");

let has_result_editor = node =>
  !List.is_empty(H.select(node, ~selector=".result"));

/* A failure shows its message alone, whatever the error. */
let check_message_alone = (error: Language.ProgramResult.error, message) => {
  let node = bar(ResultFail(error));
  check(string, "message", message, String.strip(H.inner_text(node)));
  check(bool, "no ≡ status block", false, has_status(node));
  check(bool, "no result editor", false, has_result_editor(node));
};

let tests = (
  "EvalResult",
  [
    test_case(
      "a timeout shows only its message, with the time limit",
      `Quick,
      () => {
        let node = bar(Language.ProgramResult.ResultFail(Timeout));
        check(
          string,
          "message",
          Printf.sprintf(
            "Evaluation timed out after %d s",
            Web.WorkerClient.eval_timeout_ms / 1000,
          ),
          String.strip(H.inner_text(node)),
        );
        check(
          bool,
          "no ≡ status block",
          false,
          String.is_substring(H.inner_text(node), ~substring="≡"),
        );
        check(
          bool,
          "no result editor",
          true,
          List.is_empty(H.select(node, ~selector=".result")),
        );
      },
    ),
    test_case("an unknown exception shows only its message", `Quick, () =>
      check_message_alone(UnknownException("boom"), "boom")
    ),
    test_case(
      "an evaluator error shows only its message",
      `Quick,
      () => {
        let err = Language.EvaluatorError.InvalidBuiltin("nope");
        check_message_alone(
          EvaulatorError(err),
          Language.EvaluatorError.show(err),
        );
      },
    ),
    test_case(
      "a successful result keeps the status block and result editor",
      `Quick,
      () => {
        let node =
          bar(
            ResultOk({
              result: Language.Exp.fresh(EmptyHole),
              state: Language.EvaluatorState.empty,
            }),
          );
        check(bool, "≡ status block", true, has_status(node));
        check(bool, "result editor", true, has_result_editor(node));
      },
    ),
    test_case(
      "an awaiting-worker result keeps the status block",
      `Quick,
      () => {
        let node = bar(ResultPending(AwaitingWorkerAck));
        check(bool, "≡ status block", true, has_status(node));
        check(bool, "result editor", true, has_result_editor(node));
      },
    ),
    test_case(
      "a pending result keeps the status block",
      `Quick,
      () => {
        let node = bar(Language.ProgramResult.ResultPending(Evaluating));
        check(
          bool,
          "≡ status block",
          true,
          String.is_substring(H.inner_text(node), ~substring="≡"),
        );
      },
    ),
  ],
);
