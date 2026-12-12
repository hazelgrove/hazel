/* The result bar under a cell, as rendered for a failed evaluation. */

open Alcotest;
module H = Virtual_dom_test_helpers.Node_helpers;

let bar = (result): H.t =>
  Virtual_dom.Vdom.Node.div(
    Web.EvalResult.View.result_bar(~code_view=None, result),
  )
  |> H.unsafe_convert_exn;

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
