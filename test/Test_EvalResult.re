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

/* Pending marks over a run of quick edits, as when dragging a slider: each
   edit sends a new request to the worker, and the request's own reuse plan
   may come long after it. */
module Incr = Test_Evaluator_Incremental;

let statics_of = (exp: Language.Exp.t): Haz3lcore.CachedStatics.t => {
  let (info_map, elaborated) = Incr.statics_and_elab(exp);
  {
    term: exp,
    elaborated,
    info_map,
    error_ids: [],
    warning_ids: [],
    completion: None,
    targets: Language.Sample.no_targets,
  };
};

let request = (exp, model) =>
  Web.EvalResult.Update.calculate(
    ~settings=Language.CoreSettings.on,
    ~queue_worker=Some(_ => ()),
    ~is_edited=true,
    statics_of(exp),
    model,
  );

let plan_arrives = (plan, model) =>
  Web.EvalResult.Update.update(
    ~settings=Web.Settings.Model.init,
    Web.EvalResult.Update.UpdateStreamingEval(
      Language.IncrEval.outbox_of_completed(plan),
    ),
    model,
  ).Web.Updated.model;

let is_pending = (def: Language.Exp.t, model) =>
  List.mem(
    Web.EvalResult.Model.pending_eval_ids(model),
    Language.Exp.rep_id(def),
    ~equal=Language.Id.equal,
  );

let test_quick_edits_keep_reused_unmarked = () => {
  let exp1 =
    Test_Evaluator_Prelude.parse_exp(
      "let slider = 1 in let table = 10 + 20 in slider + table",
    );
  /* Each edit changes only the slider's number, keeping every id. */
  let exp2 = Incr.replace_int_lit(~from=1, ~to_=2, exp1);
  let exp3 = Incr.replace_int_lit(~from=2, ~to_=3, exp2);
  let exp4 = Incr.replace_int_lit(~from=3, ~to_=4, exp3);
  let slider = Incr.nth_top_level_rhs(0, exp1);
  let table = Incr.nth_top_level_rhs(1, exp1);
  let (_, _, prev) = Incr.eval_incr(exp1);
  let plan2 = Incr.reuse_plan(~prev, exp2);
  check(
    bool,
    "the plan for the first edit reuses table",
    true,
    List.mem(
      Language.IncrEval.visible_ids(plan2),
      Language.Exp.rep_id(table),
      ~equal=Language.Id.equal,
    ),
  );
  let model = Web.EvalResult.Model.init |> request(exp2);
  check(
    bool,
    "before any plan, table is pending",
    true,
    is_pending(table, model),
  );
  let model = model |> plan_arrives(plan2) |> request(exp3);
  check(
    bool,
    "next edit: table is not pending",
    false,
    is_pending(table, model),
  );
  check(
    bool,
    "next edit: slider is pending",
    true,
    is_pending(slider, model),
  );
  let model = model |> request(exp4);
  check(
    bool,
    "an edit before the last request's plan: table is not pending",
    false,
    is_pending(table, model),
  );
  let model = model |> plan_arrives(Language.IncrEval.empty);
  check(
    bool,
    "a plan that does not reuse table puts it back",
    true,
    is_pending(table, model),
  );
};

let fail = model =>
  Web.EvalResult.Update.update(
    ~settings=Web.Settings.Model.init,
    Web.EvalResult.Update.UpdateResult(
      Language.ProgramResult.(ResultFail(Timeout)),
    ),
    model,
  ).Web.Updated.model;

/* A failed run empties the reuse cache, so the next request reruns every
   definition: the last plan must not hide any of their pending marks. */
let test_failure_drops_the_last_plan = () => {
  let exp1 =
    Test_Evaluator_Prelude.parse_exp(
      "let slider = 1 in let table = 10 + 20 in slider + table",
    );
  let exp2 = Incr.replace_int_lit(~from=1, ~to_=2, exp1);
  let exp3 = Incr.replace_int_lit(~from=2, ~to_=3, exp2);
  let table = Incr.nth_top_level_rhs(1, exp1);
  let (_, _, prev) = Incr.eval_incr(exp1);
  let plan2 = Incr.reuse_plan(~prev, exp2);
  /* The second request(exp2) is no edit: it takes in the failure. */
  let model =
    Web.EvalResult.Model.init
    |> request(exp2)
    |> plan_arrives(plan2)
    |> fail
    |> request(exp2)
    |> request(exp3);
  check(
    bool,
    "after a failure, table is pending",
    true,
    is_pending(table, model),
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
      "quick edits leave definitions the last plan reused unmarked",
      `Quick,
      test_quick_edits_keep_reused_unmarked,
    ),
    test_case(
      "a failed run drops the last plan, so every definition shows pending",
      `Quick,
      test_failure_drops_the_last_plan,
    ),
  ],
);
