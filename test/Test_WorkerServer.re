/**
 * Round-trip tests for the eval-worker encodings (issue #2368).
 *
 * Two things matter: Marshal (the active encoding) stays depth-proof through
 * structuredClone, and every encoding is isomorphic (decode ∘ encode = id) on a
 * normal program. Deep failure of direct/sexp is NOT asserted — raw
 * structuredClone on a deep graph overflows V8's native stack and segfaults
 * node uncatchably (in-browser it throws a catchable RangeError; that asymmetry
 * is why the app wraps the metrics path in try/catch).
 */
open Alcotest;
open Language;

/* The same serializer postMessage applies to its argument. */
let structured_clone: 'a. 'a => 'a = x =>
  Js_of_ocaml.Js.Unsafe.fun_call(
    Js_of_ocaml.Js.Unsafe.pure_js_expr(
      "(function (x) { return structuredClone(x); })",
    ),
    [|Js_of_ocaml.Js.Unsafe.inject(x)|],
  );

/* Encode -> (clone?) -> decode through one encoding; the abstract encoded type
 * stays inside the closure so this composes over all encodings uniformly. */
let rt_of_encoding =
    (encoding: (module WorkerServer.ENCODING))
    : (
        (~clone: bool, WorkerServer.ServerMessage.t) =>
        WorkerServer.ServerMessage.t
      ) => {
  module M = (val encoding);
  (~clone, msg) => {
    let w = M.encode_response(msg);
    let w = clone ? structured_clone(w) : w;
    M.decode_response(w);
  };
};

/* The evaluator time the worker reports back. Carried by the fixture so every
 * encoding is exercised on a Time_ns.Span crossing the boundary, not just on the
 * expression. */
let eval_time: Util.TimeUtil.span = Core.Time_ns.Span.of_ms(12.5);

let response_of_exp = (e: Exp.t): WorkerServer.ServerMessage.t =>
  WorkerServer.ServerMessage.Result({
    request_id: 1,
    response: [("cell", Ok((e, EvaluatorState.empty)))],
    eval_time,
  });

let parse = (s: string): Exp.t =>
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => fail("Failed to parse: " ++ s)
  };

/* Marshal must stay depth-proof: a `Parens`-nesting 20k deep round-trips
 * through structuredClone. Built iteratively so the fixture itself doesn't
 * recurse; compared as marshaled bytes since polymorphic `=` would recurse. */
let test_marshal_depth_proof = (): test_case(_) =>
  test_case(
    "Marshal: deep (20k) through structuredClone",
    `Quick,
    () => {
      let e = ref(Exp.fresh(EmptyHole));
      for (_ in 1 to 20000) {
        e := Exp.fresh(Parens(e^));
      };
      let rt = rt_of_encoding((module WorkerServer.MarshalEncoding));
      let resp = response_of_exp(e^);
      check(
        string,
        "round-trips to identical bytes",
        Marshal.to_string(resp, []),
        Marshal.to_string(rt(~clone=true, resp), []),
      );
    },
  );

/* Every encoding is isomorphic on a normal program: decode ∘ encode preserves
 * the expression. */
let test_isomorphic =
    (~name: string, encoding: (module WorkerServer.ENCODING)): test_case(_) =>
  test_case(
    name ++ ": isomorphic",
    `Quick,
    () => {
      let rt = rt_of_encoding(encoding);
      let e = parse("let x = [1, 2, 3] in x");
      switch (rt(~clone=true, response_of_exp(e))) {
      | WorkerServer.ServerMessage.Result({
          response: [("cell", Ok((e', _))), ..._],
          _,
        }) =>
        check(bool, "decoded equals original", true, Exp.fast_equal(e, e'))
      | _ => fail("round-trip did not preserve response shape")
      };
    },
  );

/* The Evaluation panel reads its `eval` column straight off the wire, so the
 * span has to survive the active encoding intact — it is an Int63 under the
 * hood, not a plain int or float. */
let test_eval_time_round_trips = (): test_case(_) =>
  test_case(
    "Marshal: evaluator time survives the round trip",
    `Quick,
    () => {
      let rt = rt_of_encoding((module WorkerServer.MarshalEncoding));
      switch (rt(~clone=true, response_of_exp(parse("1 + 1")))) {
      | WorkerServer.ServerMessage.Result({ eval_time: span, _ }) =>
        check(
          bool,
          "same span",
          true,
          Core.Time_ns.Span.equal(span, eval_time),
        )
      | _ => fail("round-trip did not preserve response shape")
      };
    },
  );

/* Span's yojson converters are hand-written (Core provides none), so pin the
 * representation: integer nanoseconds out, the same span back. Exercised on the
 * converters directly rather than through a whole message, since some types
 * inside a response define yojson converters that raise. */
let test_span_yojson = (): test_case(_) =>
  test_case(
    "yojson: a span round-trips as nanoseconds",
    `Quick,
    () => {
      let json = Util.TimeUtil.yojson_of_span(eval_time);
      check(
        string,
        "encoded as nanoseconds",
        Yojson.Safe.to_string(json),
        "12500000",
      );
      check(
        bool,
        "same span",
        true,
        Core.Time_ns.Span.equal(
          Util.TimeUtil.span_of_yojson(json),
          eval_time,
        ),
      );
    },
  );

/* A request that covers only some keys must not drop the rest of the one in
 * flight: Next onto a task slide re-requested YourImpl alone, and HiddenTests
 * never got its result. */
let test_supersede_keeps_other_keys = () =>
  test_case(
    "supersede keeps the other keys of the request in flight",
    `Quick,
    () => {
      let value: WorkerServer.Request.value = {
        expr: parse("1"),
        eval_info_map: EvalInfo.empty,
        prev: IncrEval.empty,
        foreign: [],
        store_refresh: false,
      };
      let replies = ref([]);
      let callbacks = (caller): Web.WorkerClient.callbacks => {
        on_result: r =>
          replies := replies^ @ List.map(r, ~f=((key, _)) => (caller, key)),
        on_timeout: _ => (),
        on_ack: _ => (),
        on_stream: (_, _) => (),
      };
      let prev: Web.WorkerClient.latest = {
        request: {
          request_id: 1,
          batch: [("hidden", value), ("impl", value)],
        },
        callbacks: callbacks("old"),
        ack_retries: 0,
      };
      let (batch, merged) =
        Web.WorkerClient.supersede(
          Some(prev),
          [("impl", value)],
          callbacks("new"),
        );
      check(
        list(string),
        "old batch's other key rides along",
        ["impl", "hidden"],
        List.map(batch, ~f=fst),
      );
      let ok = Ok((parse("1"), EvaluatorState.empty));
      merged.on_result([("impl", ok), ("hidden", ok)]);
      check(
        list(pair(string, string)),
        "each reply goes to the caller that asked",
        [("old", "hidden"), ("new", "impl")],
        replies^,
      );
    },
  );

/* Shared fixtures for the supersede tests: callbacks that log which caller
 * each key's reply, timeout, ack and stream was routed to. */
let supersede_value = (): WorkerServer.Request.value => {
  expr: parse("1"),
  eval_info_map: EvalInfo.empty,
  prev: IncrEval.empty,
  foreign: [],
  store_refresh: false,
};

let test_foreign_refresh = () =>
  test_case(
    "Marshal keeps each store and program across refreshes",
    `Quick,
    () => {
      module Wire = WorkerServer.MarshalEncoding;
      let base = supersede_value();
      let send = (request_id, expr, store) => {
        let value = {
          ...base,
          expr,
          foreign: [("rpm", store)],
          store_refresh: true,
        };
        let request =
          WorkerServer.ClientMessage.Evaluate({
            request_id,
            batch: [("tree", value)],
          });
        let encoded = structured_clone(Wire.encode_request(request));
        () =>
          check(
            string,
            "self-contained request",
            WorkerServer.ClientMessage.show(request),
            WorkerServer.ClientMessage.show(Wire.decode_request(encoded)),
          );
      };
      let first = send(1, base.expr, parse("2"));
      let next = send(2, base.expr, parse("3"));
      let edit = send(3, parse("4"), parse("3"));
      edit();
      next();
      first();
    },
  );

let logging_callbacks =
    (log: ref(list((string, string, string))), caller)
    : Web.WorkerClient.callbacks => {
  let keys = items => List.map(items, ~f=fst);
  let note = (kind, key) => log := log^ @ [(caller, kind, key)];
  {
    on_result: r => List.iter(keys(r), ~f=note("result")),
    on_timeout: b => List.iter(keys(b), ~f=note("timeout")),
    on_ack: a => List.iter(keys(a), ~f=note("ack")),
    on_stream: (key, _) => note("stream", key),
  };
};

let latest_of = (id, keys, callbacks): Web.WorkerClient.latest => {
  request: {
    request_id: id,
    batch: List.map(keys, ~f=key => (key, supersede_value())),
  },
  callbacks,
  ack_retries: 0,
};

/* Fire every callback for [keys], in a fixed order. */
let fire_all = (callbacks: Web.WorkerClient.callbacks, keys) => {
  let ok = Ok((parse("1"), EvaluatorState.empty));
  callbacks.on_result(List.map(keys, ~f=key => (key, ok)));
  callbacks.on_timeout(List.map(keys, ~f=key => (key, supersede_value())));
  callbacks.on_ack(List.map(keys, ~f=key => (key, supersede_value())));
  List.iter(keys, ~f=key => callbacks.on_stream(key, IncrEval.empty_outbox));
};

let test_supersede_routes_all_callbacks = () =>
  test_case(
    "supersede routes timeout, ack and stream like results",
    `Quick,
    () => {
      let log = ref([]);
      let prev =
        latest_of(1, ["hidden", "impl"], logging_callbacks(log, "old"));
      let (_, merged) =
        Web.WorkerClient.supersede(
          Some(prev),
          [("impl", supersede_value())],
          logging_callbacks(log, "new"),
        );
      fire_all(merged, ["impl", "hidden"]);
      check(
        list(triple(string, string, string)),
        "each kind of callback goes to the caller that asked",
        [
          ("old", "result", "hidden"),
          ("new", "result", "impl"),
          ("old", "timeout", "hidden"),
          ("new", "timeout", "impl"),
          ("old", "ack", "hidden"),
          ("new", "ack", "impl"),
          ("new", "stream", "impl"),
          ("old", "stream", "hidden"),
        ],
        log^,
      );
    },
  );

let test_supersede_nothing_to_carry = () =>
  test_case(
    "supersede with nothing to carry returns the new request unchanged",
    `Quick,
    () => {
      let log = ref([]);
      let fresh = logging_callbacks(log, "new");
      let batch = [("a", supersede_value()), ("b", supersede_value())];
      let keys = b => List.map(b, ~f=fst);
      /* no request in flight */
      let (b0, c0) = Web.WorkerClient.supersede(None, batch, fresh);
      check(list(string), "no prev: batch", ["a", "b"], keys(b0));
      fire_all(c0, ["a"]);
      /* the new batch covers every old key: old callbacks are dropped */
      let prev = latest_of(1, ["a"], logging_callbacks(log, "old"));
      let (b1, c1) = Web.WorkerClient.supersede(Some(prev), batch, fresh);
      check(list(string), "covered: batch", ["a", "b"], keys(b1));
      fire_all(c1, ["a"]);
      check(
        bool,
        "old callbacks never fire",
        true,
        List.for_all(log^, ~f=((who, _, _)) => String.equal(who, "new")),
      );
      check(int, "all four callbacks fired, twice", 8, List.length(log^));
    },
  );

let test_supersede_twice = () =>
  test_case(
    "supersede twice keeps each key with its original caller",
    `Quick,
    () => {
      let log = ref([]);
      let a = latest_of(1, ["x", "y", "z"], logging_callbacks(log, "A"));
      let (batch_b, cb_b) =
        Web.WorkerClient.supersede(
          Some(a),
          [("y", supersede_value())],
          logging_callbacks(log, "B"),
        );
      let b: Web.WorkerClient.latest = {
        request: {
          request_id: 2,
          batch: batch_b,
        },
        callbacks: cb_b,
        ack_retries: 0,
      };
      let (batch_c, cb_c) =
        Web.WorkerClient.supersede(
          Some(b),
          [("z", supersede_value())],
          logging_callbacks(log, "C"),
        );
      check(
        list(string),
        "keys: C's first, then B's y, then A's x",
        ["z", "y", "x"],
        List.map(batch_c, ~f=fst),
      );
      let ok = Ok((parse("1"), EvaluatorState.empty));
      cb_c.on_result([("x", ok), ("y", ok), ("z", ok)]);
      check(
        list(triple(string, string, string)),
        "x to A, y to B, z to C",
        [("A", "result", "x"), ("B", "result", "y"), ("C", "result", "z")],
        log^,
      );
    },
  );

let test_cancel_drops_in_flight = () =>
  test_case(
    "cancel is idempotent when idle and stops supersede from carrying old keys",
    `Quick,
    () => {
      /* Idempotent with nothing in flight (and safe without a DOM window). */
      Web.WorkerClient.cancel();
      Web.WorkerClient.cancel();
      check(
        bool,
        "latest_request stays None",
        true,
        Option.is_none(Web.WorkerClient.latest_request^),
      );
      /* With a request in flight, cancel clears it so the next mode's request
       * does not carry the old mode's keys or invoke its callbacks. */
      let log = ref([]);
      Web.WorkerClient.latest_request :=
        Some(latest_of(1, ["old_cell"], logging_callbacks(log, "old")));
      Web.WorkerClient.cancel();
      check(
        bool,
        "latest_request cleared",
        true,
        Option.is_none(Web.WorkerClient.latest_request^),
      );
      let (batch, cb) =
        Web.WorkerClient.supersede(
          Web.WorkerClient.latest_request^,
          [("new_cell", supersede_value())],
          logging_callbacks(log, "new"),
        );
      check(
        list(string),
        "only new keys are sent",
        ["new_cell"],
        List.map(batch, ~f=fst),
      );
      fire_all(cb, ["new_cell"]);
      check(
        bool,
        "old callbacks never fire",
        true,
        List.for_all(log^, ~f=((who, _, _)) => String.equal(who, "new")),
      );
    },
  );

/* The cost gate: a request takes the incremental path when its program is
 * large or its previous evaluation was expensive. Uses id-preserving edits —
 * re-parsing would mint fresh ids and nothing could be reused regardless of
 * the gate. */
let request =
    (~prev=IncrEval.empty, exp: Exp.t)
    : (WorkerServer.key, WorkerServer.Request.value) => {
  let (info_map, elab) = Test_Evaluator_Incremental.statics_and_elab(exp);
  (
    "cell",
    {
      expr: elab,
      eval_info_map:
        Test_Evaluator_Incremental.eval_info_of_statics(info_map),
      prev,
      foreign: [],
      store_refresh: false,
    },
  );
};

let test_store_progress = () =>
  test_case(
    "A store refresh streams observations without replay entries",
    `Quick,
    () => {
      let (_, req) =
        request(parse("let k = 4 in test k == 4 end; test k == 5 end; k"));
      let normal = WorkerServer.progress_for(req);
      let project =
        WorkerServer.progress_for({
          ...req,
          store_refresh: true,
        });
      let evaluation =
        Evaluator.start_yielding_evaluation(
          ~eval_info=req.eval_info_map,
          ~env=Builtins.env_init,
          req.expr,
        );
      let rec step = (acc, evaluation) => {
        let slice = Evaluator.run_yielding_slice(~step_budget=3, evaluation);
        let update = Evaluator.drain_streaming_outbox(evaluation);
        let full = IncrEval.merge_outbox(normal(update), acc);
        let expected = StreamCollector.collect_stream_state(full, req.expr);
        let compact = project(update);
        check(
          bool,
          "no provisional cache",
          true,
          IncrEval.is_empty(compact.completed),
        );
        let actual = StreamCollector.collect_stream_state(compact, req.expr);
        check(
          string,
          "same observations",
          EvaluatorState.show({
            ...expected,
            incr_eval: IncrEval.empty,
          }),
          EvaluatorState.show(actual),
        );
        switch (slice) {
        | EvaluationYielded(next) => step(full, next)
        | EvaluationCompleted((_, state)) =>
          check(
            int,
            "both tests reached the UI",
            2,
            List.length(TestMap.to_list(actual.tests)),
          );
          check(
            bool,
            "complete cache survives",
            false,
            IncrEval.is_empty(state.incr_eval),
          );
          let compact = WorkerServer.result_state(~store_refresh=true, state);
          check(
            bool,
            "cheap refresh omits replay entries",
            true,
            IncrEval.is_empty(compact.incr_eval),
          );
          check(
            string,
            "final observations preserved",
            EvaluatorState.show({
              ...EvaluatorState.clear_transient(state),
              incr_eval: IncrEval.empty,
            }),
            EvaluatorState.show(compact),
          );
          let retained =
            WorkerServer.result_state(~store_refresh=false, state);
          check(
            bool,
            "an edit keeps the cache",
            true,
            phys_equal(state.incr_eval, retained.incr_eval),
          );
          let expensive = {
            ...state,
            incr_eval: {
              ...state.incr_eval,
              steps: WorkerServer.incremental_min_prev_steps,
            },
          };
          check(
            bool,
            "expensive evaluation keeps cache",
            true,
            phys_equal(
              expensive.incr_eval,
              WorkerServer.result_state(~store_refresh=true, expensive).
                incr_eval,
            ),
          );
        };
      };
      step(IncrEval.empty_outbox, evaluation);
    },
  );

let test_refresh_reuse = () =>
  test_case(
    "Refresh replays pure work and reruns indirect foreign reads and their dependents",
    `Quick,
    () => {
      let saved = ForeignStore.snapshot();
      let (_, req) =
        request(
          parse(
            {|let scale = 2 + 3 in
          test scale == 5 end;
          let read = fun () -> foreign_query(ForeignRef(("rpm", 1)), fun x : Int -> x + 1, 0.) in
          let rpm = read(()) in
          let scaled = rpm * scale in
          test scaled == 10 end;
          scaled + 1|},
          ),
        );
      let run = (prev, foreign, expected) => {
        ForeignStore.replace_all(foreign);
        let evaluation =
          Evaluator.start_yielding_evaluation(
            ~retain_descendants=false,
            ~eval_info=req.eval_info_map,
            ~prev,
            ~env=Builtins.env_init,
            req.expr,
          );
        let rec finish = evaluation =>
          switch (Evaluator.run_yielding_slice(~step_budget=7, evaluation)) {
          | EvaluationYielded(next) => finish(next)
          | EvaluationCompleted((answer, state)) =>
            check(
              bool,
              "live result",
              true,
              Exp.fast_equal(
                answer,
                IdTagged.FreshGrammar.Exp.int(expected),
              ),
            );
            check(
              int,
              "replayed and current tests",
              2,
              List.length(TestMap.to_list(state.tests)),
            );
            check(
              int,
              "dependent test changes on write and recovers on removal",
              expected == 11 ? 0 : 1,
              TestMap.count_status(Fail, TestMap.to_list(state.tests)),
            );
            if (!IncrEval.is_empty(prev)) {
              check(
                bool,
                "also reused pure work",
                false,
                Id.Map.is_empty(state.incr_eval.reused),
              );
            };
            state.incr_eval;
          };
        finish(evaluation);
      };
      Exn.protect(
        ~finally=() => ForeignStore.replace_all(saved),
        ~f=
          () => {
            let rpm = n => [("rpm", IdTagged.FreshGrammar.Exp.int(n))];
            let first = run(IncrEval.empty, [], 11);
            check(
              bool,
              "recorded pure work",
              false,
              IncrEval.is_empty(first),
            );
            let second = run(first, rpm(3), 21);
            let third = run(second, rpm(4), 26);
            ignore(run(third, [], 11));
          },
      );
    },
  );

let test_report_replay = () =>
  test_case(
    "A result can reuse only the exact test instances sent to this worker client",
    `Quick,
    () => {
      module Wire = WorkerServer.Active;
      let sent = Wire.reports();
      let received = Wire.reports();
      let (_, input) =
        request(parse("test 1 == 1 end; test 2 == 3 end; 4"));
      let tests =
        switch (WorkerServer.evaluate_sync(input)) {
        | Ok((_, state)) => state.tests
        | Error(_) => fail("test fixture failed")
        };
      let reports = TestMap.to_list(tests);
      check(int, "two distinct reports", 2, List.length(reports));
      let message = (request_id, tests): WorkerServer.ServerMessage.t => {
        let expr = IdTagged.FreshGrammar.Exp.int(request_id);
        let state = {
          ...EvaluatorState.empty,
          tests,
          step_count: request_id,
        };
        Result({
          request_id,
          response: [("cell", Ok((expr, state)))],
          eval_time,
        });
      };
      let run = (id, tests) => {
        let msg = message(id, tests);
        let encoded = Wire.encode_response(~reports=sent, msg);
        let decoded =
          Wire.decode_response(~reports=received, structured_clone(encoded));
        check(bool, "same full result", true, Poly.equal(msg, decoded));
        encoded;
      };
      let size = bytes =>
        Core.Byte_units.bytes_int_exn(Wire.size_response(bytes));
      let first = run(1, tests);
      /* An ack can arrive between the original and its reuse. */
      ignore(
        Wire.decode_response(
          ~reports=received,
          Wire.encode_response(Ack({ request_id: 2 })),
        ),
      );
      let second = run(2, TestMap.append(TestMap.empty, tests));
      check(bool, "reports omitted", true, size(second) < size(first));
      check_raises(
        "fresh worker has no test history",
        Invalid_argument("worker test report base mismatch"),
        () =>
        ignore(Wire.decode_response(~reports=Wire.reports(), second))
      );
      let changed =
        List.fold(
          List.rev(reports), ~init=TestMap.empty, ~f=(map, (id, instances)) =>
          List.fold(instances, ~init=map, ~f=(m, report) =>
            TestMap.extend((id, report), m)
          )
        );
      check(
        bool,
        "order change sent",
        true,
        size(run(3, changed)) > size(second),
      );
      check_raises(
        "an old base cannot supply reports",
        Invalid_argument("worker test report base mismatch"),
        () =>
        ignore(Wire.decode_response(~reports=received, second))
      );
      ignore(run(4, changed));
      let with_hint =
        List.fold(
          List.rev(reports), ~init=TestMap.empty, ~f=(map, (id, instances)) =>
          List.fold(instances, ~init=map, ~f=(m, report) =>
            TestMap.extend(
              (
                id,
                {
                  ...report,
                  hint: Some("new hint"),
                },
              ),
              m,
            )
          )
        );
      check(
        bool,
        "same ids and statuses with new hints sent",
        true,
        size(run(5, with_hint)) > size(second),
      );
      let batch =
        Wire.encode_response(
          ~reports=sent,
          Result({
            request_id: 6,
            response: [],
            eval_time,
          }),
        );
      ignore(Wire.decode_response(~reports=received, batch));
      check(
        bool,
        "batch breaks reuse",
        true,
        size(run(7, with_hint)) > size(second),
      );
      ignore(run(8, TestMap.empty));
      let other =
        switch (WorkerServer.evaluate_sync(input)) {
        | Ok((_, state)) => state
        | Error(_) => fail("second test fixture failed")
        };
      let together = TestMap.append(tests, other.tests);
      check(
        bool,
        "reassembled in order",
        true,
        TestMap.same_instances(together, TestMap.append(tests, other.tests)),
      );
      check(
        bool,
        "same instances in a new order",
        false,
        TestMap.same_instances(together, TestMap.append(other.tests, tests)),
      );
    },
  );

let test_decoded_refresh = () =>
  test_case(
    "A worker receives only changed stores until a restart or edit",
    `Quick,
    () => {
      module Wire = WorkerServer.Active;
      let saved = ForeignStore.snapshot();
      let posted = ref(None);
      let received = ref(None);
      let run =
          (~compact=false, value: WorkerServer.Request.value, rpm, expected) => {
        let value = {
          ...value,
          store_refresh: true,
          foreign: [("rpm", IdTagged.FreshGrammar.Exp.int(rpm))],
        };
        let request: WorkerServer.Request.t = {
          request_id: rpm,
          batch: [("tree", value)],
        };
        let bytes =
          Wire.encode_request(~previous=?posted^, Evaluate(request));
        let size = x => Core.Byte_units.bytes_int_exn(Wire.size_request(x));
        check(
          bool,
          "smaller than a standalone request",
          compact,
          size(bytes) < size(Wire.encode_request(Evaluate(request))),
        );
        posted := Wire.program(request);
        let message =
          Wire.decode_request(~previous=?received^, structured_clone(bytes));
        switch (message) {
        | Evaluate({ batch: [(_, input)], _ } as decoded) =>
          received := Wire.program(decoded);
          switch (WorkerServer.evaluate_sync(input)) {
          | Ok((answer, _)) =>
            check(
              bool,
              "updated projection",
              true,
              Exp.fast_equal(
                answer,
                IdTagged.FreshGrammar.Exp.int(expected),
              ),
            );
            input;
          | Error(_) => fail("evaluation failed")
          };
        | Evaluate(_) => fail("expected one decoded input")
        };
      };
      Exn.protect(
        ~finally=() => ForeignStore.replace_all(saved),
        ~f=
          () => {
            let (_, value) =
              request(
                parse(
                  {|foreign_query(ForeignRef(("rpm", 1)), fun x : Int -> x + 1, 0.)|},
                ),
              );
            let first = run(value, 2, 3);
            let next = run(~compact=true, value, 3, 4);
            check(
              bool,
              "same expression",
              true,
              phys_equal(first.expr, next.expr),
            );
            check(
              bool,
              "same projection",
              true,
              phys_equal(first.eval_info_map, next.eval_info_map),
            );
            let (_, edit) =
              request(
                parse(
                  {|foreign_query(ForeignRef(("rpm", 1)), fun x : Int -> x + 2, 0.)|},
                ),
              );
            let changed = run(edit, 4, 6);
            ignore(run(~compact=true, edit, 5, 7));
            posted := None;
            received := None;
            ignore(run(edit, 6, 8));
            check(
              bool,
              "edited expression",
              false,
              phys_equal(next.expr, changed.expr),
            );
          },
      );
    },
  );

/* The cache that the worker's evaluation of a request leaves. */
let run = (~prev=?, exp: Exp.t) => {
  let (_, value) = request(~prev?, exp);
  switch (WorkerServer.start_evaluation(value)) {
  | CompletedImmediately(_) => fail("evaluation failed")
  | Yielding(evaluation) =>
    switch (
      Evaluator.run_yielding_slice(~step_budget=Int.max_value, evaluation)
    ) {
    | EvaluationCompleted((_, state)) => state.incr_eval
    | EvaluationYielded(_) => fail("evaluation yielded")
    }
  };
};

/* Id-preserving edit of the program's top-level `_ + n`: only the addend
 * literal's payload changes, every id stays (the zipper keeps the ids of
 * untouched tokens; this keeps even the edited one). */
let set_addend = (n: int, exp: Exp.t): Exp.t => {
  let rec go = (e: Exp.t): Exp.t =>
    switch (e.term) {
    | Let(p, def, body) => {
        ...e,
        term: Let(p, def, go(body)),
      }
    | BinOp(op, lhs, { term: Atom(Int(_)), _ } as rhs) => {
        ...e,
        term:
          BinOp(
            op,
            lhs,
            {
              ...rhs,
              term: Atom(Int(Bigint.of_int(n))),
            },
          ),
      }
    | _ => fail("expected `let ... in _ + n`")
    };
  go(exp);
};

/* Id of the `fib(19)` application in the elaboration. */
let fib_19_id = (elab: Exp.t): Id.t => {
  let found = ref(None);
  let rec strip = (e: Exp.t) =>
    switch (e.term) {
    | Parens(e) => strip(e)
    | _ => e
    };
  let f_exp = (continue, e: Exp.t): Exp.t => {
    switch (e.term) {
    | Ap(_, _, arg) =>
      switch (strip(arg).term) {
      | Atom(Int(n)) when String.equal(Bigint.to_string(n), "19") =>
        found := Some(Exp.rep_id(e))
      | _ => ()
      }
    | _ => ()
    };
    continue(e);
  };
  ignore(TermBase.Exp.map_term(~f_exp, elab));
  switch (found^) {
  | Some(id) => id
  | None => fail("no fib(19) application in the elaboration")
  };
};

/* the bug report's program, verbatim */
let fib_src = "let fib = fun x -> if x < 1 then 1 else fib(x-1) + fib(x-2) in\nfib(19) + 1";

let test_expensive_small_program_reuses = (): test_case(_) =>
  test_case(
    "an expensive small program reuses its last evaluation",
    `Quick,
    () => {
      let exp1 = Test_Evaluator_Prelude.parse_exp(fib_src);
      let (_, req1) = request(exp1);
      check(
        bool,
        "small enough that the size gate alone would skip incremental",
        true,
        Id.Map.length(req1.eval_info_map.statics)
        < WorkerServer.incremental_min_statics,
      );
      let incr1 = run(exp1);
      check(
        bool,
        "cold run has nothing to reuse",
        true,
        Id.Map.is_empty(incr1.reused),
      );
      /* the cold run went from scratch (no prev) and still recorded entries */
      let cold_steps = incr1.steps;
      check(
        bool,
        Printf.sprintf(
          "cold run is over the cost threshold (%d steps)",
          cold_steps,
        ),
        true,
        cold_steps >= WorkerServer.incremental_min_prev_steps,
      );

      let exp2 = set_addend(2, exp1);
      let (_, req2) = request(~prev=incr1, exp2);
      let fib_id = fib_19_id(req2.expr);
      let incr2 = run(~prev=incr1, exp2);
      check(
        bool,
        "the edit reuses fib(19)",
        true,
        Id.Map.mem(incr2.reused, fib_id),
      );
      /* replayed entries carry their steps, so the gate stays on */
      check(int, "cost survives reuse", cold_steps, incr2.steps);

      let exp3 = set_addend(3, exp2);
      let incr3 = run(~prev=incr2, exp3);
      check(
        bool,
        "and the next edit reuses fib(19) again",
        true,
        Id.Map.mem(incr3.reused, fib_id),
      );
    },
  );

let test_cheap_small_program_skips_reuse = (): test_case(_) =>
  test_case(
    "a cheap small program still evaluates from scratch",
    `Quick,
    () => {
      let exp1 =
        Test_Evaluator_Prelude.parse_exp(
          "let x = 1 + 2 in let y = x + 10 in y + 7",
        );
      let incr1 = run(exp1);
      check(
        bool,
        "the cold run left a cache",
        false,
        IncrEval.is_empty(incr1),
      );
      let exp2 = set_addend(2, exp1);
      check(
        bool,
        "the cache has something reusable for the edit",
        true,
        Test_Evaluator_Incremental.has_reuse(
          Test_Evaluator_Incremental.rerun(~prev=incr1, exp2),
        ),
      );
      let incr2 = run(~prev=incr1, exp2);
      check(
        bool,
        "the worker evaluates it all anyway",
        true,
        Id.Map.is_empty(incr2.reused),
      );
    },
  );

let tests = [
  (
    "WorkerClient",
    [
      test_supersede_keeps_other_keys(),
      test_supersede_routes_all_callbacks(),
      test_supersede_nothing_to_carry(),
      test_supersede_twice(),
      test_cancel_drops_in_flight(),
    ],
  ),
  (
    "WorkerServer cost gate",
    [
      test_expensive_small_program_reuses(),
      test_cheap_small_program_skips_reuse(),
    ],
  ),
  (
    "WorkerServer encodings",
    [
      test_foreign_refresh(),
      test_decoded_refresh(),
      test_report_replay(),
      test_refresh_reuse(),
      test_store_progress(),
      test_marshal_depth_proof(),
      test_eval_time_round_trips(),
      test_span_yojson(),
      test_isomorphic(~name="Marshal", (module WorkerServer.MarshalEncoding)),
      test_isomorphic(~name="Direct", (module WorkerServer.DirectEncoding)),
      test_isomorphic(~name="Sexp", (module WorkerServer.SexpEncoding)),
    ],
  ),
];
