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

/* An edit is evaluated in the worker, and before that has finished another
   comes. Meanwhile the marks of what was reused are of the evaluation that runs.
   The next one gets the cache of the last that finished: entries hold for each
   other only if one evaluation made or reused them all, and the unfinished one
   has made only a part. */
let test_superseded_evaluation = () => {
  open Language;
  let settings = {
    ...CoreSettings.off,
    statics: true,
    elaborate: true,
    dynamics: true,
  };
  let requests = ref([]);
  let calculate = (model, term) =>
    Web.EvalResult.Update.calculate(
      ~settings,
      ~queue_worker=Some(request => requests := [request, ...requests^]),
      ~is_edited=true,
      Haz3lcore.CachedStatics.init_from_term(
        ~settings,
        ~is_dynamic_term=false,
        term,
      ),
      model,
    );
  let update = (model, term, action) =>
    calculate(
      Web.EvalResult.Update.update(
        ~settings=Web.Settings.Model.init,
        action,
        model,
      ).
        model,
      term,
    );
  let last_request = (): WorkerServer.Request.value => List.hd_exn(requests^);
  let start = () => {
    let { expr, eval_info_map, prev, _ }: WorkerServer.Request.value =
      last_request();
    Evaluator.start_yielding_evaluation(
      ~prev,
      ~eval_info=eval_info_map,
      ~env=Builtins.env_init,
      expr,
    );
  };
  let finish = evaluation =>
    switch (
      Evaluator.run_yielding_slice(~step_budget=Int.max_value, evaluation)
    ) {
    | EvaluationCompleted((result, state)) =>
      Web.EvalResult.Update.UpdateResult(
        ResultOk({
          result,
          state,
        }),
      )
    | EvaluationYielded(_) => fail("evaluation yielded")
    };
  let reused = model =>
    Web.EvalResult.Model.latest_incr_eval(model).reused |> Id.Map.length;
  let exp =
    Test_Evaluator_Prelude.parse_exp(
      "let x = 1 + 2 in let y = 5 + 6 in let z = 100 in (x, y, z)",
    );
  let edited = n =>
    Test_Evaluator_Incremental.replace_int_lit(~from=100, ~to_=n, exp);

  let model = calculate(Web.EvalResult.Model.init, exp);
  let model = update(model, exp, StartStreamingEval);
  let model = update(model, exp, finish(start()));
  let finished = last_request().prev;
  check(bool, "the first has no cache", true, IncrEval.is_empty(finished));
  check(int, "and reuses nothing", 0, reused(model));

  let model = calculate(model, edited(101));
  let cache = last_request().prev;
  check(bool, "the second has one", false, IncrEval.is_empty(cache));
  let model = update(model, edited(101), StartStreamingEval);
  check(int, "no marks when it starts", 0, reused(model));
  let evaluation = start();
  let rec until_reuse = evaluation =>
    switch (Evaluator.run_yielding_slice(~step_budget=1, evaluation)) {
    | EvaluationCompleted(_) => fail("finished without reuse")
    | EvaluationYielded(evaluation) =>
      let stream = Evaluator.drain_streaming_outbox(evaluation);
      Id.Map.is_empty(stream.completed.reused)
        ? until_reuse(evaluation) : (evaluation, stream);
    };
  let (evaluation, stream) = until_reuse(evaluation);
  let model = update(model, edited(101), MergeStreamingEval(stream));
  check(int, "a mark once the first part is reused", 1, reused(model));

  let superseding = calculate(model, edited(102));
  check(
    bool,
    "a third has the cache that the second had",
    true,
    phys_equal(last_request().prev, cache),
  );
  check(int, "and no marks yet", 0, reused(superseding));

  let model = update(model, edited(101), finish(evaluation));
  check(bool, "all marks at the end", true, reused(model) >= 2);

  let query =
    Test_Evaluator_Prelude.parse_exp(
      {|let x = foreign_query(ForeignRef(("superseded", 1)), fun x -> x + 1, 1.) in (x, 100)|},
    );
  let initial = calculate(Web.EvalResult.Model.init, query);
  let initial = update(initial, query, StartStreamingEval);
  let initial = update(initial, query, finish(start()));
  check(
    bool,
    "a pre-write cache exists",
    false,
    IncrEval.is_empty(Web.EvalResult.Model.latest_incr_eval(initial)),
  );
  let count = List.length(requests^);
  let saved = ForeignStore.snapshot();
  let version = ForeignStore.version^;
  Exn.protect(
    ~finally=
      () => {
        ForeignStore.replace_all(saved);
        ForeignStore.version := version;
      },
    ~f=
      () => {
        ForeignStore.set("superseded", IdTagged.FreshGrammar.Exp.int(5));
        let refresh = calculate(initial, query);
        check(
          bool,
          "refresh streams observations only",
          true,
          last_request().store_refresh,
        );
        check(
          bool,
          "a store refresh has no pending source decorations",
          true,
          List.is_empty(Web.EvalResult.Model.pending_eval_ids(refresh)),
        );
        check(
          int,
          "write started another request",
          count + 1,
          List.length(requests^),
        );
        check(
          bool,
          "write queues a fresh evaluation",
          true,
          IncrEval.is_empty(last_request().prev),
        );
        let edit =
          Test_Evaluator_Incremental.replace_int_lit(
            ~from=100,
            ~to_=101,
            query,
          );
        let edited = calculate(refresh, edit);
        check(
          bool,
          "superseding edit streams entries",
          false,
          last_request().store_refresh,
        );
        check(
          bool,
          "a superseding source edit still has progress decorations",
          false,
          List.is_empty(Web.EvalResult.Model.pending_eval_ids(edited)),
        );
        check(
          int,
          "edit superseded the refresh",
          count + 2,
          List.length(requests^),
        );
        check(
          bool,
          "edit during refresh cannot restore pre-write entries",
          true,
          IncrEval.is_empty(last_request().prev),
        );
      },
  );
};

let test_pending_aliases = () => {
  open Language;
  let settings = {
    ...CoreSettings.off,
    statics: true,
    elaborate: true,
    dynamics: true,
  };
  let pending = source => {
    let term = Test_Evaluator_Prelude.parse_exp(source);
    let statics =
      Haz3lcore.CachedStatics.init_from_term(
        ~settings,
        ~is_dynamic_term=false,
        term,
      );
    EvalWorklist.pending_ids(statics.info_map)
    |> List.map(~f=id =>
         switch (Id.Map.find_exn(statics.info_map, id)) {
         | Info.InfoExp({ user_term, _ }) =>
           switch (Exp.term_of(user_term)) {
           | TyAlias(_) => fail("type alias spans the remaining program")
           | _ => id
           }
         | _ => fail("expected expression")
         }
       )
    |> List.length;
  };
  check(
    int,
    "only the final expression",
    1,
    pending("type A = Int in type B = A in 42"),
  );
  check(
    int,
    "both sides of the declaration",
    2,
    pending("let x = 1 in type A = Int in x"),
  );
};

let tests = (
  "EvalResult",
  [
    test_case(
      "pending expressions under type aliases",
      `Quick,
      test_pending_aliases,
    ),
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
      "an edit during an evaluation: marks and cache",
      `Quick,
      test_superseded_evaluation,
    ),
  ],
);
