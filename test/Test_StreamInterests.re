/* with Effects interest, only stream entries carrying tests, probes or
   theorems ship, completed or in flight; husks (ids + step counts) are
   dropped */

open Alcotest;
open Language;

let mk_entry = (state: EvaluatorState.t): IncrEval.entry(EvaluatorState.t) => {
  prev_elab: Exp.fresh(EmptyHole),
  prev_reuse_map: IncrEval.empty_reuse_map,
  prev_probe_targets: EvalInfo.ProbeTargets(SubexpProbeTargets.empty),
  value: Exp.fresh(EmptyHole),
  state,
  seq: 0,
};

let husk = mk_entry(EvaluatorState.empty_at(0));
let with_test =
  mk_entry({
    ...EvaluatorState.empty_at(0),
    tests: [(Id.mk(), [])],
  });

let outbox_of = (entries: list((Id.t, IncrEval.entry(EvaluatorState.t)))) =>
  IncrEval.{
    completed: {
      entries: entries |> List.to_seq |> Id.Map.of_seq,
      steps: 0,
    },
    current: None,
  };

let count = (u: IncrEval.outbox(EvaluatorState.t)) =>
  Id.Map.cardinal(u.completed.entries);

let filter_as =
    (interest: WorkerServer.Request.stream_interest, u)
    : IncrEval.outbox(EvaluatorState.t) => {
  WorkerServer.current_stream_interest := interest;
  WorkerServer.filter_stream_interest(u);
};

/* a test inside one long top-level expression: it only ever shows
   mid-run through the in-flight partial */
let long_loop = "let fib = fun n -> if n < 2 then n else fib(n - 1) + fib(n - 2) in
let loop = fun k -> if k == 0 then 0 else (test fib(6) > 0 end; loop(k - 1)) in
loop(4)";

/* what the client shows after each chunk is the same under either
   interest: [Effects] drops only what no display reads */
let effects_shows_what_full_shows = (~step_budget, src) => {
  let (info_map, elab) =
    Test_Evaluator_Incremental.statics_and_elab(
      Test_Evaluator_Prelude.parse_exp(src),
    );
  let eval_info = Test_Evaluator_Incremental.eval_info_of_statics(info_map);
  let shown = (interest, merged, inc, update) => {
    merged := IncrEval.merge_outbox(filter_as(interest, update), merged^);
    let (inc', state) =
      StreamCollector.collect_stream_state_inc(~prev=inc^, merged^, elab);
    inc := inc';
    state;
  };
  let (full, full_inc) = (ref(IncrEval.empty_outbox), ref(None));
  let (effects, effects_inc) = (ref(IncrEval.empty_outbox), ref(None));
  let tested_mid_run = ref(false);
  let rec drive = ev =>
    switch (Evaluator.run_yielding_slice(~step_budget, ev)) {
    | Evaluator.EvaluationYielded(ev) =>
      let update = Evaluator.drain_streaming_outbox(ev);
      let f = shown(Full, full, full_inc, update);
      let e = shown(Effects, effects, effects_inc, update);
      check(
        bool,
        "same tests",
        true,
        EvaluatorState.get_tests(f) == EvaluatorState.get_tests(e),
      );
      check(
        bool,
        "same probes",
        true,
        Id.Map.bindings(EvaluatorState.get_probes(f))
        == Id.Map.bindings(EvaluatorState.get_probes(e)),
      );
      if (EvaluatorState.get_tests(e) != []) {
        tested_mid_run := true;
      };
      drive(ev);
    | Evaluator.EvaluationCompleted(_) => ()
    };
  drive(
    Evaluator.start_yielding_evaluation(
      ~eval_info,
      ~env=Builtins.env_init,
      elab,
    ),
  );
  check(bool, "a test shows mid-run", true, tested_mid_run^);
};

/* the stream interest a queued request carries is this run's worklist
   demand: Full only after an edit since load, with the highlight on */
let queued_interest = (~edited_since_load) => {
  let saved = EvalWorklist.compute_enabled^;
  EvalWorklist.compute_enabled := true;
  let ce =
    Web.CellEditor.Model.mk(
      Haz3lcore.Editor.Model.mk(
        ~root=Exp,
        Test_AgentTools.mk_zipper("let a = 1 in a"),
      ),
    );
  let requests = ref([]);
  let _: Web.EvalResult.Model.t =
    Web.EvalResult.Update.calculate(
      ~settings=CoreSettings.on,
      ~queue_worker=Some(r => requests := [r, ...requests^]),
      ~is_edited=true,
      Web.CodeEditable.Model.get_statics(ce.editor),
      {
        ...Web.EvalResult.Model.init,
        edited_since_load,
      },
    );
  EvalWorklist.compute_enabled := saved;
  switch (requests^) {
  | [r] => r.stream
  | _ => fail("expected one queued request")
  };
};

let tests = [
  (
    "StreamInterests",
    [
      test_case("a load run asks for Effects", `Quick, () =>
        check(
          bool,
          "Effects",
          true,
          queued_interest(~edited_since_load=false) == Effects,
        )
      ),
      test_case("a run after an edit asks for Full", `Quick, () =>
        check(
          bool,
          "Full",
          true,
          queued_interest(~edited_since_load=true) == Full,
        )
      ),
      test_case("husk entries carry no effects", `Quick, () =>
        check(bool, "husk", false, WorkerServer.entry_has_effects(husk))
      ),
      test_case("test-bearing entries carry effects", `Quick, () =>
        check(bool, "test", true, WorkerServer.entry_has_effects(with_test))
      ),
      test_case(
        "Effects interest drops husks, keeps tests",
        `Quick,
        () => {
          WorkerServer.current_stream_interest := WorkerServer.Request.Effects;
          let u =
            outbox_of([(Id.mk(), husk), (Id.mk(), with_test)])
            |> WorkerServer.filter_stream_interest;
          check(int, "kept", 1, count(u));
        },
      ),
      test_case(
        "Effects interest: all-husk chunk becomes empty",
        `Quick,
        () => {
          WorkerServer.current_stream_interest := WorkerServer.Request.Effects;
          let u =
            outbox_of([(Id.mk(), husk)])
            |> WorkerServer.filter_stream_interest;
          check(bool, "empty", true, IncrEval.outbox_is_empty(u));
        },
      ),
      test_case(
        "Effects interest keeps an in-flight partial with effects",
        `Quick,
        () => {
          let with_current = (state: EvaluatorState.t) => {
            ...outbox_of([]),
            current:
              Some({
                id: Id.mk(),
                state,
              }),
          };
          let kept = state =>
            Option.is_some(filter_as(Effects, with_current(state)).current);
          check(bool, "test kept", true, kept(with_test.state));
          check(bool, "husk dropped", false, kept(husk.state));
        },
      ),
      test_case(
        "Effects shows what Full shows, mid-run",
        `Quick,
        () => {
          effects_shows_what_full_shows(~step_budget=50, long_loop);
          /* tests completing inside top-level bindings */
          List.iter(
            step_budget =>
              effects_shows_what_full_shows(
                ~step_budget,
                Test_StreamCollector.shared_fn,
              ),
            [10, 100],
          );
        },
      ),
      test_case(
        "Full interest ships everything",
        `Quick,
        () => {
          WorkerServer.current_stream_interest := WorkerServer.Request.Full;
          let u =
            outbox_of([(Id.mk(), husk), (Id.mk(), with_test)])
            |> WorkerServer.filter_stream_interest;
          check(int, "kept", 2, count(u));
        },
      ),
    ],
  ),
];
