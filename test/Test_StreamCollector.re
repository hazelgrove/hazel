open Alcotest;
open Haz3lcore;
open Language;

/* at every chunk of a yielding evaluation, the incremental stream
   collector agrees with the full-walk one. [seed] is what the client
   holds before the first chunk: the worker's reuse plan, whose entries
   keep the previous run's [seq] */
let check_parity =
    (
      ~step_budget: int,
      ~prev: EvaluatorState.incr_eval=IncrEval.empty,
      ~seed: IncrEval.t(EvaluatorState.t)=IncrEval.empty,
      ~eval_info: EvalInfo.t,
      elab: DHExp.t,
    )
    : unit => {
  let merged = ref(IncrEval.outbox_of_completed(seed));
  let inc = ref(None);
  let chunks = ref(0);
  let compare_states = () => {
    let walk = StreamCollector.collect_stream_state(merged^, elab);
    let (inc', fast) =
      StreamCollector.collect_stream_state_inc(~prev=inc^, merged^, elab);
    inc := inc';
    let differ = (what, get) =>
      compare(get(walk), get(fast)) == 0 ? [] : [what];
    switch (
      differ("probes", EvaluatorState.get_probes)
      @ differ("tests", EvaluatorState.get_tests)
    ) {
    | [] => ()
    | ds =>
      fail(
        "budget "
        ++ string_of_int(step_budget)
        ++ ", chunk "
        ++ string_of_int(chunks^)
        ++ ": the incremental collector's "
        ++ String.concat(" and ", ds)
        ++ " differ from the walk's",
      )
    };
  };
  if (!IncrEval.is_empty(seed)) {
    compare_states();
  };
  let rec drive = ev =>
    switch (Evaluator.run_yielding_slice(~step_budget, ev)) {
    | Evaluator.EvaluationYielded(ev) =>
      let update = Evaluator.drain_streaming_outbox(ev);
      if (!IncrEval.outbox_is_empty(update)) {
        merged := IncrEval.merge_outbox(update, merged^);
        incr(chunks);
        compare_states();
      };
      drive(ev);
    | Evaluator.EvaluationCompleted((_, final_state)) =>
      let (_, fast) =
        StreamCollector.collect_stream_state_inc(~prev=inc^, merged^, elab);
      check(
        bool,
        "final streamed tests <= evaluated tests",
        true,
        List.length(EvaluatorState.get_tests(fast))
        <= List.length(EvaluatorState.get_tests(final_state)),
      );
    };
  drive(
    Evaluator.start_yielding_evaluation(
      ~prev,
      ~eval_info,
      ~env=Builtins.env_init,
      ~reuse_stream=seed,
      elab,
    ),
  );
  check(bool, "chunks streamed", true, chunks^ > 0);
};

let mega_1k = () => {
  let settings = CoreSettings.on;
  let ctx = Builtins.ctx_init(Some(Operators.default_mode));
  let term = MakeTerm.go(CorpusUtil.mega_seg("mega-1k.hz")).term;
  let (info_map, elab) = Statics.mk_unmemoized(settings, ctx, term);
  let eval_info =
    EvalInfo.of_info_map(
      ~probe_all=false,
      ~targets=Sample.no_targets,
      info_map,
    );
  check_parity(~step_budget=2000, ~eval_info, elab);
};

/* a test inside a function shared by several top-level bindings: each
   call's test instance belongs both to the binding that completes and,
   while it runs, to the in-flight partial */
let shared_fn = "let slow = fun n -> if n < 2 then n else slow(n - 1) + slow(n - 2) in
let f = fun x -> (test slow(8) + x > 0 end; x) in
let a = f(1) in
let b = f(2) in
let c = f(3) in
let d = f(4) in
a + b + c + d";

let budgets = [10, 37, 50, 100, 250, 333, 500];

let shared_fn_small_budgets = () => {
  let (info_map, elab) =
    Test_Evaluator_Incremental.statics_and_elab(
      Test_Evaluator_Prelude.parse_exp(shared_fn),
    );
  let eval_info = Test_Evaluator_Incremental.eval_info_of_statics(info_map);
  List.iter(
    step_budget => check_parity(~step_budget, ~eval_info, elab),
    budgets,
  );
};

/* a rerun after an id-preserving edit to [d]: the client starts from
   the reuse plan (a, b, c with the old run's seqs), then the stream
   adds d with new ones */
let reuse_seeded = () => {
  let exp = Test_Evaluator_Prelude.parse_exp(shared_fn);
  let (_, _, prev) = Test_Evaluator_Incremental.eval_incr(exp);
  let edited =
    Test_Evaluator_Incremental.replace_int_lit(~from=4, ~to_=5, exp);
  let (info_map, elab) = Test_Evaluator_Incremental.statics_and_elab(edited);
  let eval_info = Test_Evaluator_Incremental.eval_info_of_statics(info_map);
  let seed =
    ReusePass.reuse_pass(~prev, ~eval_info, ~env=Builtins.env_init, elab);
  check(bool, "the rerun reuses something", false, IncrEval.is_empty(seed));
  List.iter(
    step_budget => check_parity(~step_budget, ~prev, ~seed, ~eval_info, elab),
    budgets,
  );
};

/* two editors' streams folded in alternation: each keeps its own
   collector state in its model, so neither re-indexes its elab when the
   other's chunk lands, and each agrees with the full walk */
let two_editors_interleaved = () => {
  let settings = CoreSettings.on;
  let start = src => {
    let ce =
      Web.CellEditor.Update.calculate(
        ~settings,
        ~is_edited=false,
        ~statics_mode=Force,
        ~queue_worker=Some(_ => ()),
        ~stitch=x => x,
        Web.CellEditor.Model.mk(
          Editor.Model.mk(~root=Exp, Test_AgentTools.mk_zipper(src)),
        ),
      );
    let statics = Web.CodeEditable.Model.get_statics(ce.editor);
    let model = ce.result;
    let elab = statics.elaborated;
    let eval_info =
      EvalInfo.of_info_map(
        ~probe_all=false,
        ~targets=statics.targets,
        statics.info_map,
      );
    let rec drive = (ev, acc) =>
      switch (Evaluator.run_yielding_slice(~step_budget=50, ev)) {
      | Evaluator.EvaluationYielded(ev) =>
        let update = Evaluator.drain_streaming_outbox(ev);
        drive(
          ev,
          IncrEval.outbox_is_empty(update) ? acc : [update, ...acc],
        );
      | Evaluator.EvaluationCompleted(_) => List.rev(acc)
      };
    let chunks =
      drive(
        Evaluator.start_yielding_evaluation(
          ~prev=IncrEval.empty,
          ~eval_info,
          ~env=Builtins.env_init,
          ~reuse_stream=IncrEval.empty,
          elab,
        ),
        [],
      );
    (statics, elab, ref(model), ref(IncrEval.empty_outbox), chunks);
  };
  let fold = ((statics, elab, model, merged, _), i, chunk) => {
    let action: Web.EvalResult.Update.t =
      i == 0 ? UpdateStreamingEval(chunk) : MergeStreamingEval(chunk);
    merged := IncrEval.merge_outbox(chunk, merged^);
    let before =
      Util.Calc.get_saved(None, model^.Web.EvalResult.Model.stream_inc);
    let updated =
      Web.EvalResult.Update.update(
        ~settings=Web.Settings.Model.init,
        action,
        model^,
      );
    model :=
      Web.EvalResult.Update.calculate(
        /* as CellEditor passes it, so the run isn't requeued */
        ~settings={
          ...settings,
          assist: false,
        },
        ~queue_worker=Some(_ => ()),
        ~is_edited=false,
        statics,
        updated.model,
      );
    switch (
      before,
      Util.Calc.get_saved(None, model^.Web.EvalResult.Model.stream_inc),
    ) {
    | (Some(b), Some(a)) =>
      check(
        bool,
        "chunk " ++ string_of_int(i) ++ ": no re-index",
        true,
        StreamCollector.Inc.shares_index(b, a),
      )
    | (None, _) when i == 0 => ()
    | _ => fail("chunk " ++ string_of_int(i) ++ ": collector state lost")
    };
    let walk = StreamCollector.collect_stream_state(merged^, elab);
    switch (
      Util.Calc.get_saved(None, model^.Web.EvalResult.Model.streaming_state)
    ) {
    | Some(fast) =>
      check(
        bool,
        "tests agree with the walk",
        true,
        compare(
          EvaluatorState.get_tests(walk),
          EvaluatorState.get_tests(fast),
        )
        == 0,
      );
      check(
        bool,
        "probes agree with the walk",
        true,
        compare(
          EvaluatorState.get_probes(walk),
          EvaluatorState.get_probes(fast),
        )
        == 0,
      );
    | None => fail("no streaming state at chunk " ++ string_of_int(i))
    };
  };
  let e1 = start(shared_fn);
  let e2 =
    start(
      "let fib = fun n -> if n < 2 then n else fib(n - 1) + fib(n - 2) in
let g = fun x -> (test fib(7) + x > 0 end; x) in
let p = g(1) in
let q = g(2) in
p + q",
    );
  let (_, _, _, _, c1) = e1;
  let (_, _, _, _, c2) = e2;
  check(
    bool,
    "both stream several chunks "
    ++ string_of_int(List.length(c1))
    ++ " "
    ++ string_of_int(List.length(c2)),
    true,
    List.length(c1) > 2 && List.length(c2) > 2,
  );
  let rest =
    fun
    | [] => []
    | [_, ...tl] => tl;
  let rec alternate = (i, c1, c2) =>
    switch (c1, c2) {
    | ([], []) => ()
    | _ =>
      switch (c1) {
      | [ch, ..._] => fold(e1, i, ch)
      | [] => ()
      };
      switch (c2) {
      | [ch, ..._] => fold(e2, i, ch)
      | [] => ()
      };
      alternate(i + 1, rest(c1), rest(c2));
    };
  alternate(0, c1, c2);
};

let tests = (
  "StreamCollector",
  [
    test_case("incremental = full walk on mega-1k", `Quick, mega_1k),
    test_case(
      "incremental = full walk, test in a shared function, small budgets",
      `Quick,
      shared_fn_small_budgets,
    ),
    test_case(
      "incremental = full walk on a rerun seeded by its reuse plan",
      `Quick,
      reuse_seeded,
    ),
    test_case(
      "two editors' streams interleaved: each keeps its own collector",
      `Quick,
      two_editors_interleaved,
    ),
  ],
);
