/* The result bar under a cell, for each kind of evaluation result. */

open Alcotest;
module H = Virtual_dom_test_helpers.Node_helpers;

/* Renders the bar with a [code_view] that records whether it was called and
   returns a marker node, so tests can check that the result editor is built
   (and placed inside [.result]) only when there is a result. */
let bar = (result): (H.t, bool) => {
  let called = ref(false);
  let code_view = () => {
    called := true;
    Some(
      Virtual_dom.Vdom.(
        Node.div(~attrs=[Attr.classes(["code-view-marker"])], [])
      ),
    );
  };
  let node =
    Virtual_dom.Vdom.Node.div(
      Web.EvalResult.View.result_bar(~code_view, result),
    )
    |> H.unsafe_convert_exn;
  (node, called^);
};

let has_status = node =>
  String.is_substring(H.inner_text(node), ~substring="≡");

let has_result_editor = node =>
  !List.is_empty(H.select(node, ~selector=".result .code-view-marker"));

/* A failure shows its message alone, whatever the error, and never builds
   the result editor. */
let check_message_alone = (error: Language.ProgramResult.error, message) => {
  let (node, called) = bar(ResultFail(error));
  check(string, "message", message, String.strip(H.inner_text(node)));
  check(bool, "no ≡ status block", false, has_status(node));
  check(
    bool,
    "no result container",
    true,
    List.is_empty(H.select(node, ~selector=".result")),
  );
  check(bool, "result editor not built", false, called);
};

/* A result, pending or not, shows the status block and the result editor,
   with the expected styling classes on [.status] and [.result]. */
let classes_of = (node: H.t): list(string) =>
  switch (node) {
  | Element({ attributes, _ }) =>
    List.concat_map(attributes, ~f=((k, data)) =>
      String.equal(k, "class")
        ? String.split(~on=' ', data)
          |> List.filter(~f=s => !String.is_empty(s))
        : []
    )
    |> List.sort(~compare=String.compare)
  | Text(_)
  | Widget => []
  };

let check_status_and_editor =
    (
      ~status: string,
      ~status_classes: list(string),
      result: Language.ProgramResult.t('a),
    ) => {
  let (node, called) = bar(result);
  check(bool, "≡ status block", true, has_status(node));
  check(bool, "result editor built", true, called);
  check(bool, "result editor in .result", true, has_result_editor(node));
  check(
    list(string),
    ".status classes",
    List.sort(~compare=String.compare, ["status", ...status_classes]),
    H.select_first_exn(node, ~selector=".status") |> classes_of,
  );
  check(
    list(string),
    ".result classes",
    List.sort(~compare=String.compare, ["result", status]),
    H.select_first_exn(node, ~selector=".result") |> classes_of,
  );
};

let tests = (
  "EvalResult",
  [
    test_case(
      "a timeout shows only its message, with the time limit", `Quick, () =>
      check_message_alone(
        Timeout,
        Printf.sprintf(
          "Evaluation timed out after %d s",
          Web.WorkerClient.eval_timeout_ms / 1000,
        ),
      )
    ),
    test_case("an unknown exception shows only its message", `Quick, () =>
      check_message_alone(UnknownException("boom"), "boom")
    ),
    test_case("a program nested too deeply shows only a message", `Quick, () =>
      check_message_alone(
        NestedTooDeeply(Checking),
        "This program is nested too deeply to be checked",
      )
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
      () =>
      check_status_and_editor(
        ~status="ok",
        ~status_classes=["ok"],
        ResultOk({
          result: Language.Exp.fresh(EmptyHole),
          state: Language.EvaluatorState.empty,
        }),
      )
    ),
    test_case(
      "an awaiting-worker result keeps the status block and result editor",
      `Quick,
      () =>
      check_status_and_editor(
        ~status="pending",
        ~status_classes=["pending", "pending-ack"],
        ResultPending(AwaitingWorkerAck),
      )
    ),
    test_case(
      "an evaluating result keeps the status block and result editor",
      `Quick,
      () =>
      check_status_and_editor(
        ~status="pending",
        ~status_classes=["pending", "pending-evaluating"],
        ResultPending(Evaluating),
      )
    ),
    test_case(
      "an unchanged calculate does not rebuild EvalInfo",
      `Quick,
      () => {
        let term =
          Haz3lcore.Parser.to_term(
            "let x = 1 + 2 in let y = x + 3 in let z = y + 4 in z",
            ~root=Exp,
          )
          |> Option.value_exn;
        let check_unchanged = (~probe_all, label) => {
          let settings = {
            ...Language.CoreSettings.off,
            statics: true,
            elaborate: true,
            dynamics: true,
            probe_all,
          };
          let statics =
            Haz3lcore.CachedStatics.init_from_term(
              ~settings,
              ~is_dynamic_term=false,
              term,
            );
          let model =
            Web.EvalResult.Update.calculate(
              ~settings,
              ~queue_worker=Some(_ => ()),
              ~is_edited=false,
              statics,
              Web.EvalResult.Model.init,
            );
          let before_eq = Language.IdTagged.built^;
          ignore(
            Language.Exp.fast_equal_with_annotations(
              statics.elaborated,
              statics.elaborated,
            ),
          );
          let eq_nodes = Language.IdTagged.built^ - before_eq;
          let before = Language.IdTagged.built^;
          let _ =
            Web.EvalResult.Update.calculate(
              ~settings,
              ~queue_worker=Some(_ => ()),
              ~is_edited=false,
              statics,
              model,
            );
          let extra_nodes = Language.IdTagged.built^ - before - eq_nodes;
          check(int, label, 0, extra_nodes);
        };
        check_unchanged(
          ~probe_all=true,
          "unchanged calculate with probe_all does not walk elaborated AST",
        );
        check_unchanged(
          ~probe_all=false,
          "unchanged calculate without probe_all does not walk elaborated AST",
        );
      },
    ),
    test_case(
      "a program too deep to check says so until another one can be",
      `Quick,
      () => {
        open Language;
        let asked = ref(0);
        let calculate = (statics, model) =>
          Web.EvalResult.Update.calculate(
            ~settings=CoreSettings.on,
            ~queue_worker=Some(_ => incr(asked)),
            ~is_edited=true,
            statics,
            model,
          );
        let update = (action, model) =>
          Web.EvalResult.Update.update(
            ~settings=Web.Settings.Model.init,
            action,
            model,
          ).
            model;
        let checked = text =>
          Haz3lcore.CachedStatics.init_from_term(
            ~settings=CoreSettings.on,
            ~is_dynamic_term=false,
            Exp.fresh(Atom(String(text))),
          );
        let shows = (what, expected, model: Web.EvalResult.Model.t) =>
          check(
            string,
            what,
            expected,
            switch (Util.Calc.get_value(model.result)) {
            | ResultFail(error) => Web.EvalResult.View.error_msg(error)
            | ResultPending(_) => "pending"
            | ResultOk(_) => "a result"
            },
          );
        let too_deep = "This program is nested too deeply to be checked";
        let model = calculate(checked("one"), Web.EvalResult.Model.init);
        shows("a program that can be checked", "pending", model);
        check(int, "asked for its result", 1, asked^);
        let model = calculate(Haz3lcore.CachedStatics.too_deep, model);
        shows("one that is too deep", too_deep, model);
        /* The answer for the first program comes late. */
        let answer =
          ProgramResult.ResultOk(
            ProgramResult.{
              result: Exp.fresh(EmptyHole),
              state: EvaluatorState.empty,
            },
          );
        let model =
          model
          |> update(UpdateResult(answer))
          |> calculate(Haz3lcore.CachedStatics.too_deep);
        shows("after an answer for another program", too_deep, model);
        check(int, "nothing more was asked", 1, asked^);
        let model = calculate(checked("two"), model);
        shows("the next program", "pending", model);
        check(int, "asked for that one's result", 2, asked^);
        shows(
          "its result",
          "a result",
          update(UpdateResult(answer), model),
        );
      },
    ),
  ],
);
