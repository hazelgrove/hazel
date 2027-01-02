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

/* A cell with a result, so that its editor is cached. */
let cached_result_cell = (): Web.CellEditor.Model.t => {
  let settings = Web.Settings.Model.init;
  let z = Haz3lcore.Parser.to_zipper(~root=Exp, "1 + 1") |> Option.value_exn;
  let editor = Haz3lcore.Editor.Model.mk(z, ~root=Exp);
  Web.CellEditor.Model.mk(editor)
  |> Web.CellEditor.Update.calculate(
       ~settings=settings.core, ~is_edited=true, ~queue_worker=None, ~stitch=x =>
       x
     );
};

let with_result =
    (
      result: Language.ProgramResult.t(Language.ProgramResult.inner),
      cell: Web.CellEditor.Model.t,
    )
    : Web.CellEditor.Model.t => {
  let settings = Web.Settings.Model.init;
  Web.CellEditor.Update.update(
    ~settings,
    ResultAction(UpdateResult(result)),
    cell,
  ).
    model
  |> Web.CellEditor.Update.calculate(
       ~settings=settings.core, ~is_edited=false, ~queue_worker=None, ~stitch=x =>
       x
     );
};

let check_hidden_result = () => {
  let cell_ok = cached_result_cell();
  let cell_pending = with_result(ResultPending(Evaluating), cell_ok);
  let cell_fail = with_result(ResultFail(Timeout), cell_pending);
  let cursor_of = (cell: Web.CellEditor.Model.t) =>
    Web.EvalResult.Selection.get_cursor_info(
      ~inject=_ => Ui_effect.Ignore,
      ~selection=Evaluation(),
      cell.result,
    );
  check(
    bool,
    "ok result exposes cursor editor",
    true,
    Option.is_some(cursor_of(cell_ok).editor),
  );
  check(
    bool,
    "pending result keeps cached cursor editor",
    true,
    Option.is_some(cursor_of(cell_pending).editor),
  );
  let fail_cursor = cursor_of(cell_fail);
  check(
    bool,
    "failed result hides cursor editor",
    false,
    Option.is_some(fail_cursor.editor),
  );
  check(
    int,
    "failed result exposes no contextual actions",
    0,
    List.length(fail_cursor.contextual_actions),
  );
};

let check_result_hidden_by_settings = () => {
  let settings = {
    ...Web.Settings.Model.init.core,
    dynamics: false,
  };
  let cell =
    cached_result_cell()
    |> Web.CellEditor.Update.calculate(
         ~settings, ~is_edited=false, ~queue_worker=None, ~stitch=x =>
         x
       );
  let cursor =
    Web.EvalResult.Selection.get_cursor_info(
      ~inject=_ => Ui_effect.Ignore,
      ~selection=Evaluation(),
      cell.result,
    );
  check(
    bool,
    "evaluation off hides cursor editor",
    false,
    Option.is_some(cursor.editor),
  );
};

let update_result = (action, model) =>
  Web.EvalResult.Update.update(
    ~settings=Web.Settings.Model.init,
    action,
    model,
  ).
    model;

let evaluation_settings = {
  ...Language.CoreSettings.off,
  statics: true,
  elaborate: true,
  dynamics: true,
};

let calculate =
    (
      ~settings=evaluation_settings,
      ~queue_worker=None,
      ~incremental_eval=?,
      model,
      term,
    ) => {
  let settings =
    switch (incremental_eval) {
    | Some(incremental_eval) => {
        ...settings,
        incremental_eval,
      }
    | None => settings
    };
  Web.EvalResult.Update.calculate(
    ~settings,
    ~queue_worker,
    ~is_edited=true,
    Haz3lcore.CachedStatics.init_from_term(
      ~settings,
      ~is_dynamic_term=false,
      term,
    ),
    model,
  );
};

/* Read the editor itself. A result is shown below the last binding
   of the program. A sibling expression has its own scope. */
let constructor_result = (program, expected) => {
  open Haz3lcore;
  let term = Test_Evaluator_Prelude.parse_exp(program);
  let model = calculate(Web.EvalResult.Model.init, term);
  switch (model.display) {
  | Evaluation(Calculated(Some((_, editor)))) =>
    let text =
      Zipper.unselect_and_zip(~erase_buffer=true, editor.editor.state.zipper)
      |> Printer.of_segment(~holes="?");
    /* Layout may break a parenthesized type definition across lines. */
    let spelling = text =>
      String.filter(text, ~f=Fn.non(Char.is_whitespace));
    check(string, program, spelling(expected), spelling(text));
  | _ => fail("no result editor")
  };
};

let constructor_names = () => {
  let m = "module M={type T=+ C(Int)} in ";
  let n = "module M={type T=+ C(Bool)} in ";
  let local = "(" ++ m ++ "M.C(1))";
  constructor_result(m ++ "M.C(1)", "M.C(1)");
  constructor_result(
    "module Shape={type T=+ Circle(Int)+Square(Int)} in [Shape.Circle(1),Shape.Square(2)]",
    "[Shape.Circle(1), Shape.Square(2)]",
  );
  constructor_result("module M={type T=+ C(Int); let x=C(1)} in M.x", "C(1)");
  constructor_result("type T=+ C(Int) in C(1)", "C(1)");
  constructor_result("type A=Int in type T=+ C(A) in C(1)", "C(1)");
  constructor_result("type R=(a=R -> Int) in type T=+ C(R) in C", "C");
  constructor_result("let x=" ++ local ++ " in x", "C(1)");
  constructor_result(n ++ "let x=" ++ local ++ " in x", "C(1)");
  constructor_result(
    "let f=fun (m:{type T=+ C(Int)}) -> m.C(1) in " ++ m ++ "f(M)",
    "C(1)",
  );
  constructor_result(
    m ++ "let v=M.C(1) in " ++ n ++ "(v,M.C(true))",
    "(C(1), M.C(true))",
  );
};

let constructor_collisions = () => {
  let m = "module M={type T=+ C(Int)} in ";
  constructor_result(
    "let f=fun (x:Int) -> " ++ m ++ "M.C(x) in f(1)",
    "C(1)",
  );
  constructor_result(
    "module A : {let v : + C(Int)} = {module M={type T=+ C(Int)};let v=M.C(1)} in A.v",
    "C(1)",
  );
  constructor_result(m ++ "module N=M in N.C(1)", "N.C(1)");
  constructor_result(
    m ++ "module N={type T=+ C(Bool)} in (M.C(1),N.C(true))",
    "(M.C(1), N.C(true))",
  );
  constructor_result(
    "type U=+ C(Bool) in (" ++ m ++ "M.C(1))",
    "(type t = + C(Int) in C)(1)",
  );
  let both = "((type t = + C(Int) in C)(1), (type t' = + C(Bool) in C)(true))";
  constructor_result(
    "((" ++ m ++ "M.C(1)),(module M={type T=+ C(Bool)} in M.C(true)))",
    both,
  );
  constructor_result(
    "((type T=+ C(Int) in C(1)),(type T=+ C(Bool) in C(true)))",
    both,
  );
};

let result_statics = program =>
  switch (calculate(Web.EvalResult.Model.init, program).display) {
  | Evaluation(Calculated(Some((_, editor)))) => editor.statics
  | _ => fail("no result editor")
  };

/* The evaluator applies closures, but a result has none: they are substituted
   away at its end. So the function of a stuck call is found and marked. Here
   its type shows the missing case already, in test_unmatched only the value. */
let test_unmatched_literal = () => {
  open Language;
  let shown = src => {
    let statics = result_statics(Test_Evaluator_Prelude.parse_exp(src));
    switch (statics.term.term) {
    | Ap(_, { term: Fun(_), _ } as fn, _) =>
      check(
        bool,
        "marked: " ++ src,
        true,
        List.exists(
          Info.marks_of(Id.Map.find_exn(statics.info_map, Exp.rep_id(fn))),
          ~f=
            fun
            | InexhaustiveMatch(_) => true
            | _ => false,
        ),
      )
    | _ => fail("not a call of a bare function: " ++ src)
    };
  };
  List.iter(
    ~f=shown,
    [
      "(fun 3 -> 0)(2)",
      "((fun 3 -> 0))(2)",
      "((fun 3 -> 0) : Int -> Int)(2)",
      "let y = 5 in let f = fun 3 -> y in f(2)",
    ],
  );
};

/* A result still knows which value was missed when the coverage
   check on types alone could not give an example. */
let test_unmatched = () => {
  open Language;
  let shown = (src, expected) => {
    let program = Test_Evaluator_Prelude.parse_exp(src);
    let (info, _) = StandaloneProgram.statics_and_elab(program);
    check(
      int,
      "no source error in " ++ src,
      0,
      List.length(Statics.Map.error_ids(info)),
    );
    let statics = result_statics(program);
    let ctx = Haz3lcore.ExpToSegment.result_context(program, info);
    let witnesses =
      List.concat_map(statics.error_ids, ~f=id =>
        List.filter_map(
          Info.marks_of(Id.Map.find_exn(statics.info_map, id)),
          ~f=
            fun
            | InexhaustiveMatch(_, Exp(v)) =>
              Some(
                ReadBack.text_in(
                  ctx,
                  Test_ShownReadsBack.shown_with(~casts=true, ()),
                  v,
                ),
              )
            | _ => None,
        )
      );
    check(
      list(string),
      src,
      List.sort(expected, ~compare=String.compare),
      List.sort(witnesses, ~compare=String.compare),
    );
  };
  /* K is all there is of its sum, so that no case is missing at what it says. */
  let types = "type T = + C(?) in type U = + K in type V = + L(Int) in ";
  let shown = (src, expected) => shown(types ++ src, expected);
  shown("(fun K : ? -> 3)(L(2))", ["L(2)"]);
  shown("let f = fun K : ? -> 3 in (f(L(2)), f(L(4)))", ["L(2)", "L(4)"]);
  shown("let y = 5 in let f = fun K : ? -> y in f(L(2))", ["L(2)"]);
  shown("((fun K : ? -> 3) : ? -> Int)(L(2))", ["L(2)"]);
  shown("case C(L(2)) | C(K) => 0 end", ["C(L(2))"]);
  shown("let C(K) = C(L(2)) in 0", ["C(L(2))"]);
  /* Visit earlier values and the first pending binding, never its suffix. */
  shown("{ let C(K) = C(L(2)); let C(K) = C(L(4)) }", ["C(L(2))"]);
  shown(
    "let f = fun x : T -> case x | C(K) => 3 end in { module N = { let x = f(C(L(2))) }; let C(K) = C(L(4)) }",
    ["C(L(2))", "C(L(4))"],
  );
  shown("case C(2) | C(1) => 0 | _ => 1 end", []);
  shown("case C(?) | C(1) => 0 | _ => 1 end", []);
  shown("fun x -> (fun K : ? -> 3)(L(2))", []);
  shown("if ? then (fun K : ? -> 3)(L(2)) else 3", []);
};

let test_after_empty_case = () => {
  open Language;
  let before =
    Test_Evaluator_Prelude.parse_exp(
      "let absurd : Void -> Int = fun v -> case v end in test 1 + 1 == 2 end",
    );
  let after =
    Test_Evaluator_Incremental.replace_int_lit(~from=2, ~to_=3, before);
  let statuses = model =>
    Web.EvalResult.Model.test_results(model)
    |> Option.value_exn
    |> (tests => List.map(tests.statuses, ~f=TestStatus.to_string));
  let first = calculate(Web.EvalResult.Model.init, before);
  check(list(string), "before", ["Pass"], statuses(first));
  check(
    list(string),
    "after",
    ["Fail"],
    statuses(calculate(first, after)),
  );
};

/* An edit is evaluated in the worker, and before that has finished another
   comes. Meanwhile the marks of what was reused are of the evaluation that runs.
   The next run gets exactly what this evaluation has completed. Combining
   that with entries from an earlier evaluation could mix dependencies. */
let test_superseded_evaluation = () => {
  open Language;
  let requests = ref([]);
  let calculate =
    calculate(
      ~queue_worker=
        Some(
          request => {
            let id = Web.WorkerClient.new_request_id();
            requests := [(id, request), ...requests^];
            id;
          },
        ),
    );
  let update = (model, term, action) =>
    calculate(update_result(action, model), term);
  let last_request = (): (int, WorkerServer.Request.value) =>
    List.hd_exn(requests^);
  let start = () => {
    let (_, { expr, eval_info_map, prev }: WorkerServer.Request.value) =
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
  let (id1, req1) = last_request();
  let model = update(model, exp, Answer(id1, StartStreamingEval));
  let model = update(model, exp, Answer(id1, finish(start())));
  let finished = req1.prev;
  check(bool, "the first has no cache", true, IncrEval.is_empty(finished));
  check(int, "and reuses nothing", 0, reused(model));

  let model = calculate(model, edited(101));
  let (id2, req2) = last_request();
  let cache = req2.prev;
  check(bool, "the second has one", false, IncrEval.is_empty(cache));
  let model = update(model, edited(101), Answer(id2, StartStreamingEval));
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
  let model =
    update(model, edited(101), Answer(id2, MergeStreamingEval(stream)));
  check(int, "a mark once the first part is reused", 1, reused(model));

  let superseding = calculate(model, edited(102));
  let (_, req3) = last_request();
  let sent = req3.prev;
  check(
    bool,
    "the third gets just the entries completed by the second",
    true,
    Id.Map.equal(phys_equal, stream.completed.entries, sent.entries),
  );
  check(int, "their cost", stream.completed.steps, sent.steps);
  check(int, "and no marks yet", 0, reused(superseding));

  /* The worker never sends an empty update. A nonempty one from the
     superseded run would replace the cache if accepted while waiting for
     the next ack or after a result. */
  let check_late = (msg, action, model: Web.EvalResult.Model.t) => {
    let late = update_result(action, model);
    check(bool, msg, true, phys_equal(model, late));
  };
  check_late(
    "ignores a superseded stream before acknowledgement",
    Answer(id2, MergeStreamingEval(stream)),
    superseding,
  );
  let failed =
    update(
      model,
      edited(101),
      Answer(id2, UpdateResult(ResultFail(Timeout))),
    );
  check_late(
    "ignores a stream after failure",
    Answer(id2, MergeStreamingEval(stream)),
    failed,
  );
  check_late(
    "ignores a bare stream after failure",
    MergeStreamingEval(stream),
    failed,
  );
  let model = update(model, edited(101), Answer(id2, finish(evaluation)));
  check_late(
    "ignores a stream after success",
    Answer(id2, MergeStreamingEval(stream)),
    model,
  );
  check_late(
    "ignores a bare stream after success",
    MergeStreamingEval(stream),
    model,
  );
  check(bool, "all marks at the end", true, reused(model) >= 2);
};

/* An eligible saved cache is kept when an interrupted run has only streamed
   work below the worker reuse rule, and replaced once the stream qualifies. */
let test_keeps_eligible_cache_until_stream_qualifies = () => {
  open Language;
  let requests = ref([]);
  let calculate =
    calculate(
      ~queue_worker=
        Some(
          request => {
            let id = Web.WorkerClient.new_request_id();
            requests := [(id, request), ...requests^];
            id;
          },
        ),
    );
  let update = (model, term, action) =>
    calculate(update_result(action, model), term);
  let last_request = (): (int, WorkerServer.Request.value) =>
    List.hd_exn(requests^);
  let exp =
    Test_Evaluator_Prelude.parse_exp(
      "let x = 1 + 2 in let y = 5 + 6 in let z = 100 in (x, y, z)",
    );
  let edited = n =>
    Test_Evaluator_Incremental.replace_int_lit(~from=100, ~to_=n, exp);

  let model = calculate(Web.EvalResult.Model.init, exp);
  let (id1, req1) = last_request();
  let model = update(model, exp, Answer(id1, StartStreamingEval));
  let evaluation =
    Evaluator.start_yielding_evaluation(
      ~prev=req1.prev,
      ~eval_info=req1.eval_info_map,
      ~env=Builtins.env_init,
      req1.expr,
    );
  let (result, state) =
    switch (
      Evaluator.run_yielding_slice(~step_budget=Int.max_value, evaluation)
    ) {
    | EvaluationCompleted(v) => v
    | EvaluationYielded(_) => fail("evaluation yielded")
    };
  let eligible: EvaluatorState.incr_eval = {
    ...state.incr_eval,
    steps: WorkerServer.incremental_min_steps,
  };
  let model =
    update(
      model,
      exp,
      Answer(
        id1,
        UpdateResult(
          ResultOk({
            result,
            state: {
              ...state,
              incr_eval: eligible,
            },
          }),
        ),
      ),
    );

  let model = calculate(model, edited(101));
  let (id2, req2) = last_request();
  let model = update(model, edited(101), Answer(id2, StartStreamingEval));
  let evaluation =
    Evaluator.start_yielding_evaluation(
      ~prev=req2.prev,
      ~eval_info=req2.eval_info_map,
      ~env=Builtins.env_init,
      req2.expr,
    );
  let rec until_completed = evaluation =>
    switch (Evaluator.run_yielding_slice(~step_budget=1, evaluation)) {
    | EvaluationCompleted(_) => fail("finished without streaming")
    | EvaluationYielded(evaluation) =>
      let stream = Evaluator.drain_streaming_outbox(evaluation);
      IncrEval.is_empty(stream.completed)
        ? until_completed(evaluation) : stream;
    };
  let cheap_stream = until_completed(evaluation);
  check(
    bool,
    "early stream is below the worker reuse threshold",
    true,
    cheap_stream.completed.steps < WorkerServer.incremental_min_steps,
  );
  let after_cheap =
    update(
      model,
      edited(101),
      Answer(id2, MergeStreamingEval(cheap_stream)),
    );
  let _ = calculate(after_cheap, edited(102));
  let (_, req3) = last_request();
  check(
    bool,
    "early stream keeps the eligible previous cache",
    true,
    phys_equal(eligible, req3.prev) && WorkerServer.wants_incremental(req3),
  );

  let usable_stream: IncrEval.outbox(EvaluatorState.t) = {
    ...cheap_stream,
    completed: {
      ...cheap_stream.completed,
      steps: WorkerServer.incremental_min_steps,
    },
  };
  let after_usable =
    update(
      model,
      edited(101),
      Answer(id2, MergeStreamingEval(usable_stream)),
    );
  let superseding = calculate(after_usable, edited(102));
  let (_, req4) = last_request();
  check(
    bool,
    "usable stream replaces the previous cache",
    true,
    Id.Map.equal(
      phys_equal,
      usable_stream.completed.entries,
      req4.prev.entries,
    )
    && req4.prev.steps == usable_stream.completed.steps,
  );
  let _ = calculate(superseding, edited(103));
  let (_, req5) = last_request();
  check(
    bool,
    "subsequent interruption retains the promoted stream cache",
    true,
    Id.Map.equal(
      phys_equal,
      usable_stream.completed.entries,
      req5.prev.entries,
    )
    && req5.prev.steps == usable_stream.completed.steps,
  );
};

/* The cache that the worker's evaluation of a request leaves. */
let run_worker_request = value => {
  Language.(
    switch (WorkerServer.start_evaluation(value)) {
    | CompletedImmediately(_) => fail("evaluation failed")
    | Yielding(evaluation) =>
      switch (
        Evaluator.run_yielding_slice(~step_budget=Int.max_value, evaluation)
      ) {
      | EvaluationCompleted((_, state)) => state.incr_eval
      | EvaluationYielded(_) => fail("evaluation yielded")
      }
    }
  );
};

module IncrementalSetting = {
  open Language;
  module Model = Web.EvalResult.Model;
  module Programs = Test_Evaluator_Incremental.Waiting;

  /* Give the worker the cost of an expensive run, as in the cost gate test. */
  let worker = (~incremental_eval, model: Model.t, term) => {
    let prev = Model.latest_incr_eval(model);
    let model = {
      ...model,
      incr_eval:
        Calculated({
          ...prev,
          steps:
            max(
              WorkerServer.incremental_min_steps,
              WorkerServer.incremental_min_steps_per_expression
              * (Id.Map.length(prev.entries) + 100),
            ),
        }),
    };
    let request = ref(None);
    ignore(
      calculate(
        ~queue_worker=
          Some(
            r => {
              request := Some(r);
              Web.WorkerClient.new_request_id();
            },
          ),
        ~incremental_eval,
        model,
        term,
      ),
    );
    run_worker_request(Option.value_exn(request^));
  };

  let sync = (~incremental_eval, model, term) =>
    Model.latest_incr_eval(calculate(~incremental_eval, model, term));

  /* With reuse off the cache records the edited literal and no reuse marks. */
  let from_scratch = (term, cache: EvaluatorState.incr_eval) => {
    let edited = Test_Evaluator_Incremental.nth_top_level_rhs(1, term);
    Id.Map.is_empty(cache.reused)
    && Option.exists(
         Id.Map.find(cache.entries, Exp.rep_id(edited)), ~f=entry =>
         Exp.fast_equal(entry.value, edited)
       );
  };

  /* The unchanged first binding makes this edit reusable on both paths. */
  let respects_setting = (run, model, term) => {
    let on: EvaluatorState.incr_eval =
      run(~incremental_eval=true, model, term);
    !Id.Map.is_empty(on.reused)
    && from_scratch(term, run(~incremental_eval=false, model, term));
  };

  let program = defs => "let keep = 10 + 1 in " ++ Programs.source_of(defs);
  let law =
    QuickAndSlow.law(
      ~quick=2,
      ~count=40,
      "Turning off incremental evaluation prevents reuse in the worker and on the main thread",
      QCheck.make(~print=program, Programs.program),
      defs => {
        let before = Test_Evaluator_Prelude.parse_exp(program(defs));
        let model = calculate(Model.init, before);
        let after =
          Test_Evaluator_Incremental.replace_int_lit(~from=2, ~to_=7, before);
        respects_setting(worker, model, after)
        && respects_setting(sync, model, after);
      },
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
      "a failed run says nothing of the last result's editor",
      `Quick,
      check_hidden_result,
    ),
    test_case(
      "with evaluation off, nothing is said of the last result's editor",
      `Quick,
      check_result_hidden_by_settings,
    ),
    test_case(
      "Constructor names below the last binding",
      `Quick,
      constructor_names,
    ),
    test_case(
      "Keep different sums apart in a result",
      `Slow,
      constructor_collisions,
    ),
    test_case(
      "unmatched values are identified at the result, including inside a tuple",
      `Quick,
      test_unmatched,
    ),
    test_case(
      "a function in the result is marked where its pattern misses",
      `Quick,
      test_unmatched_literal,
    ),
    test_case(
      "an edit after an empty case updates the cell's tests",
      `Quick,
      test_after_empty_case,
    ),
    test_case(
      "an edit during an evaluation: marks and cache",
      `Quick,
      test_superseded_evaluation,
    ),
    test_case(
      "an eligible cache is kept until a streamed cache qualifies",
      `Quick,
      test_keeps_eligible_cache_until_stream_qualifies,
    ),
  ]
  @ IncrementalSetting.law,
);
