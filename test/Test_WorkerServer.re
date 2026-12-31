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
};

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

/* The cost gate: a request takes the incremental path when its previous
 * evaluation took many steps for the size of its program. Uses id-preserving
 * edits — re-parsing would mint fresh ids and nothing could be reused
 * regardless of the gate. */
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
    },
  );
};

/* The cache that the worker's evaluation of a request leaves. */
let run_request = value => {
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

let run = (~prev=?, exp) => run_request(snd(request(~prev?, exp)));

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

/* Id of the `fib(17)` application in the elaboration. */
let fib_17_id = (elab: Exp.t): Id.t => {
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
      | Atom(Int(n)) when String.equal(Bigint.to_string(n), "17") =>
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
  | None => fail("no fib(17) application in the elaboration")
  };
};

/* The bug report's program, with 17 in place of 19. */
let fib_src = "let fib = fun x -> if x < 1 then 1 else fib(x-1) + fib(x-2) in\nfib(17) + 1";

/* Evaluating fib(17) takes over half a second. The quick test
   below gives the same edit costs on both sides of the reuse threshold. */
let test_expensive_small_program_reuses = (): test_case(_) =>
  test_case(
    "an expensive small program reuses its last evaluation",
    `Slow,
    () => {
      let exp1 = Test_Evaluator_Prelude.parse_exp(fib_src);
      let incr1 = run(exp1);
      check(
        bool,
        "cold run has nothing to reuse",
        true,
        Id.Map.is_empty(incr1.reused),
      );
      /* the cold run went from scratch (no prev) and still recorded entries */
      let cold_steps = incr1.steps;

      let exp2 = set_addend(2, exp1);
      let (_, req2) = request(~prev=incr1, exp2);
      let fib_id = fib_17_id(req2.expr);
      let incr2 = run_request(req2);
      check(
        bool,
        "the edit reuses fib(17)",
        true,
        Id.Map.mem(incr2.reused, fib_id),
      );
      /* replayed entries carry their steps, so the gate stays on */
      check(int, "cost survives reuse", cold_steps, incr2.steps);

      let exp3 = set_addend(3, exp2);
      let incr3 = run(~prev=incr2, exp3);
      check(
        bool,
        "and the next edit reuses fib(17) again",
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
      let run_at = steps =>
        run(
          ~prev={
            ...incr1,
            steps,
          },
          exp2,
        );
      let reused = steps => !Id.Map.is_empty(run_at(steps).reused);
      check(
        bool,
        "the worker evaluates it all anyway",
        false,
        reused(incr1.steps),
      );
      let threshold = WorkerServer.incremental_min_steps;
      check(bool, "just below the threshold", false, reused(threshold - 1));
      let incr_at = run_at(threshold);
      check(
        bool,
        "at the threshold",
        true,
        !Id.Map.is_empty(incr_at.reused),
      );
      check(bool, "cold run recorded steps", true, incr1.steps > 0);
      /* Replayed entries carry their steps, so the gate stays on. */
      check(int, "cost survives reuse", incr1.steps, incr_at.steps);
    },
  );

/* The rule alone, on requests that differ only in the two numbers it reads. */
let test_reuse_rule = (): test_case(_) =>
  test_case(
    "reuses after enough steps, in all and for each expression",
    `Quick,
    () => {
      let exp = Test_Evaluator_Prelude.parse_exp("let x = 1 in x + 1");
      let incr = run(exp);
      let (_, value) = request(~prev=incr, exp);
      let (_, entry) = Id.Map.min_elt_exn(value.eval_info_map.statics);
      let sized = (size): Id.Map.t(EvalInfo.entry) =>
        List.init(size, ~f=_ => (Id.mk(), entry)) |> Id.Map.of_list;
      let value = (~entries=incr.entries, ~size, ~steps, ()) => {
        ...value,
        eval_info_map: {
          ...value.eval_info_map,
          statics: sized(size),
        },
        prev: {
          ...incr,
          entries,
          steps,
        },
      };
      let expect = (msg, expected, value) => {
        check(bool, msg, expected, WorkerServer.wants_incremental(value));
        let sent = WorkerServer.without_unused_cache(value);
        check(
          bool,
          msg ++ ": the cache is sent only if it is used",
          expected,
          !IncrEval.is_empty(sent.prev),
        );
        check(
          bool,
          msg ++ ": the worker decides as the client did",
          expected,
          WorkerServer.wants_incremental(sent),
        );
      };
      let least = WorkerServer.incremental_min_steps;
      let each = WorkerServer.incremental_min_steps_per_expression;
      let size = 2 * least / each;
      expect(
        "short, few steps",
        false,
        value(~size=5, ~steps=least - 1, ()),
      );
      expect("short, many steps", true, value(~size=5, ~steps=least, ()));
      expect(
        "long, few steps for its size",
        false,
        value(~size, ~steps=each * size - 1, ()),
      );
      expect(
        "long, many steps for its size",
        true,
        value(~size, ~steps=each * size, ()),
      );
      expect(
        "nothing to reuse",
        false,
        value(~entries=Id.Map.empty, ~size, ~steps=each * size, ()),
      );
    },
  );

let test_stream_is_due = (): test_case(_) =>
  test_case(
    "a stream update waits for as much evaluation as the last took to send",
    `Quick,
    () => {
      let due = (unsent, last_send) =>
        WorkerServer.stream_is_due(
          ~unsent=Time_ns.Span.of_ms(unsent),
          ~last_send=Time_ns.Span.of_ms(last_send),
        );
      check(bool, "the first is sent after one slice", true, due(15., 0.));
      check(bool, "too soon", false, due(15., 80.));
      check(bool, "enough evaluated", true, due(80., 80.));
    },
  );

let collect_streamed_tests =
    (messages: list(WorkerServer.ServerMessage.t), expr: Exp.t) => {
  let outbox =
    List.fold_left(messages, ~init=IncrEval.empty_outbox, ~f=(acc, msg) =>
      switch (msg) {
      | WorkerServer.ServerMessage.Stream({ update, _ }) =>
        IncrEval.merge_outbox(update, acc)
      | Ack(_)
      | Result(_)
      | Coverage(_) => acc
      }
    );
  StreamCollector.collect_stream_state(outbox, expr).tests |> TestMap.count;
};

let drive_throttled_slices =
    (
      ~step_budget: int,
      ~step_limit: int,
      req_value: WorkerServer.Request.value,
    )
    : list(WorkerServer.ServerMessage.t) => {
  let req: WorkerServer.Request.t = {
    request_id: 1,
    batch: [("cell", req_value)],
  };
  let messages = ref([]);
  let post = msg => messages := messages^ @ [msg];
  let model =
    WorkerServer.run_scheduled_slice(
      ~post,
      {
        latest_request: Some(req),
        runtime: Starting,
        slice_already_scheduled: false,
      },
    );
  /* Pretend a prior stream update took long enough that stream_is_due stays
   * false for the rest of the run. */
  let model =
    switch (model.runtime) {
    | Running(r) => {
        ...model,
        runtime:
          Running({
            ...r,
            last_send: Time_ns.Span.of_sec(60.),
          }),
      }
    | Idle
    | Starting => fail("expected Running")
    };
  let rec drive = m =>
    switch (m.WorkerServer.runtime) {
    | Idle => ()
    | Starting
    | Running(_) =>
      drive(
        WorkerServer.run_scheduled_slice(~post, ~step_budget, ~step_limit, m),
      )
    };
  drive(model);
  messages^;
};

let result_error =
    (messages: list(WorkerServer.ServerMessage.t))
    : option(ProgramResult.error) =>
  List.find_map(messages, ~f=msg =>
    switch (msg) {
    | WorkerServer.ServerMessage.Result({ response: [(_, Error(err))], _ }) =>
      Some(err)
    | Result(_)
    | Ack(_)
    | Stream(_)
    | Coverage(_) => None
    }
  );

let test_timeout_flushes_held_back_stream = (): test_case(_) =>
  test_case(
    "worker timeout flushes held-back stream updates",
    `Quick,
    () => {
      let exp =
        Test_Evaluator_Prelude.parse_exp(
          "let _ = test 1 == 1 end in let f = fun x -> f(x) in f(0)",
        );
      let (_, req_value) = request(exp);
      let messages =
        drive_throttled_slices(~step_budget=25, ~step_limit=200, req_value);
      check(
        bool,
        "hit worker timeout",
        true,
        switch (result_error(messages)) {
        | Some(ProgramResult.Timeout) => true
        | Some(EvaulatorError(_) | UnknownException(_))
        | None => false
        },
      );
      check(
        int,
        "completed test was flushed before Timeout",
        1,
        collect_streamed_tests(messages, req_value.expr),
      );
    },
  );

let test_exception_flushes_held_back_stream = (): test_case(_) =>
  test_case(
    "worker exception flushes held-back stream updates",
    `Quick,
    () => {
      let exp =
        Test_Evaluator_Prelude.parse_exp(
          "let _ = test 1 == 1 end in let x = 1 + 2 in x",
        );
      let (_, orig_req) = request(exp);
      let rec replace_body = (e: Exp.t): Exp.t =>
        switch (e.term) {
        | Let(p, d, b) => {
            ...e,
            term: Let(p, d, replace_body(b)),
          }
        /* Only walk the top-level let chain; every other expression is the
         * final body to replace with the failing builtin call. */
        | _ =>
          Exp.fresh(
            Ap(
              Forward,
              Exp.fresh(BuiltinFun("nonexistent_builtin")),
              Exp.fresh(Atom(Int(Bigint.of_int(0)))),
            ),
          )
        };
      let req_value = {
        ...orig_req,
        expr: replace_body(orig_req.expr),
      };
      let messages =
        drive_throttled_slices(~step_budget=25, ~step_limit=10000, req_value);
      check(
        bool,
        "hit evaluator error",
        true,
        switch (result_error(messages)) {
        | Some(ProgramResult.EvaulatorError(_)) => true
        | Some(Timeout | UnknownException(_))
        | None => false
        },
      );
      check(
        int,
        "completed test was flushed before exception",
        1,
        collect_streamed_tests(messages, orig_req.expr),
      );
    },
  );

/* Whether stream updates are due is set by hand below, not left to the clock:
 * after a send that took a minute none is, after one that took no time the
 * next is. */
let with_last_send = (last_send, model: WorkerServer.model) =>
  switch (model.runtime) {
  | Running(running) => {
      ...model,
      runtime:
        Running({
          ...running,
          last_send,
        }),
    }
  | Idle
  | Starting => model
  };
let nothing_due = with_last_send(Time_ns.Span.of_sec(60.));
let all_due = with_last_send(Time_ns.Span.zero);

let start_batch = (batch: WorkerServer.Request.batch): WorkerServer.model => {
  latest_request:
    Some({
      request_id: 1,
      batch,
    }),
  runtime: Starting,
  slice_already_scheduled: false,
};

let recording_post = () => {
  let messages: ref(list(WorkerServer.ServerMessage.t)) = ref([]);
  (msg => messages := messages^ @ [msg], messages);
};

let streams = (messages: list(WorkerServer.ServerMessage.t)) =>
  List.filter_map(messages, ~f=msg =>
    switch (msg) {
    | Stream({ key, update, _ }) => Some((key, update))
    | Ack(_)
    | Result(_)
    | Coverage(_) => None
    }
  );

let tests_program = "let _ = test 1 == 1 end in let _ = test 2 == 2 end in let f = fun x -> f(x) in f(0)";

let test_updates_held_back_then_sent = (): test_case(_) =>
  test_case(
    "stream updates are held back, then sent together",
    `Quick,
    () => {
      let (_, value) =
        request(Test_Evaluator_Prelude.parse_exp(tests_program));
      let (post, messages) = recording_post();
      let slice = WorkerServer.run_scheduled_slice(~post, ~step_budget=25);
      let rec run = (n, model) =>
        n == 0 ? model : run(n - 1, slice(nothing_due(model)));
      let model = run(20, slice(start_batch([("cell", value)])));
      check(
        int,
        "nothing is sent while none is due",
        0,
        List.length(messages^),
      );
      let model = slice(all_due(model));
      check(int, "one update once it is due", 1, List.length(messages^));
      check(
        int,
        "it has what the slices before it completed",
        2,
        collect_streamed_tests(messages^, value.expr),
      );
      switch (model.runtime) {
      | Running({ unsent, last_send, _ }) =>
        check(
          bool,
          "the wait starts again",
          true,
          Time_ns.Span.(unsent == zero && last_send < of_sec(60.)),
        )
      | Idle
      | Starting => fail("still evaluating")
      };
    },
  );

let test_last_item_sends_no_update = (): test_case(_) =>
  test_case(
    "the last item of a batch sends its result and no update before it",
    `Quick,
    () => {
      let (_, value) =
        request(Test_Evaluator_Prelude.parse_exp("let x = 1 + 2 in x + 3"));
      let sent = keys => {
        let (post, messages) = recording_post();
        let rec drive = (model: WorkerServer.model) =>
          switch (model.runtime) {
          | Idle => ()
          | Starting
          | Running(_) =>
            drive(
              WorkerServer.run_scheduled_slice(~post, nothing_due(model)),
            )
          };
        drive(start_batch(List.map(keys, ~f=key => (key, value))));
        check(
          bool,
          "the result comes last",
          true,
          switch (
            List.filter(messages^, ~f=msg =>
              switch (msg) {
              | Coverage(_) => false
              | Ack(_)
              | Stream(_)
              | Result(_) => true
              }
            )
            |> List.last
          ) {
          | Some(Result({ response, _ })) =>
            List.equal(String.equal, keys, List.map(response, ~f=fst))
          | Some(Ack(_) | Stream(_) | Coverage(_))
          | None => false
          },
        );
        List.map(streams(messages^), ~f=fst);
      };
      check(list(string), "alone", [], sent(["a"]));
      check(
        list(string),
        "after others",
        ["a", "b"],
        sent(["a", "b", "c"]),
      );
    },
  );

let test_page_leaves_out_unused_cache = (): test_case(_) =>
  test_case(
    "the page sends a cache only if the worker would use it",
    `Quick,
    () => {
      let exp = Test_Evaluator_Prelude.parse_exp("let x = 1 in x + 1");
      let incr = run(exp);
      let with_steps = steps =>
        snd(
          request(
            ~prev={
              ...incr,
              steps,
            },
            exp,
          ),
        );
      let least = WorkerServer.incremental_min_steps;
      let callbacks = logging_callbacks(ref([]), "page");
      let has_cache = batch =>
        List.map(batch, ~f=((key, value: WorkerServer.Request.value)) =>
          (key, !IncrEval.is_empty(value.prev))
        );
      let batch = [
        ("few", with_steps(least - 1)),
        ("many", with_steps(least)),
      ];
      let expected = [("few", false), ("many", true)];
      let (sent, _) = Web.WorkerClient.prepare(None, batch, callbacks);
      check(list(pair(string, bool)), "alone", expected, has_cache(sent));
      let (sent, _) =
        Web.WorkerClient.prepare(
          Some(latest_of(1, ["old"], callbacks)),
          batch,
          callbacks,
        );
      check(
        list(pair(string, bool)),
        "with what the request before still owes",
        expected @ [("old", false)],
        has_cache(sent),
      );
    },
  );

/* An edit of the 18 while fib(18) still runs. The page and the worker's loop
 * are both the real ones, with nothing but the messages between them. */
let test_edit_while_running_keeps_what_finished = (): test_case(_) =>
  test_case(
    "an edit while a program runs keeps what had finished",
    `Slow,
    () => {
      let exp =
        Test_Evaluator_Prelude.parse_exp(
          "let fib = fun x -> if x < 1 then 1 else fib(x-1) + fib(x-2) in let a = fib(17) in let b = fib(18) in a + b",
        );
      let settings = CoreSettings.on;
      let calculate = (exp, model) => {
        let queued = ref(None);
        let model =
          Web.EvalResult.Update.calculate(
            ~settings,
            ~queue_worker=Some(value => queued := Some(value)),
            ~is_edited=true,
            Haz3lcore.CachedStatics.init_from_term(
              ~settings,
              ~is_dynamic_term=false,
              exp,
            ),
            model,
          );
        (model, queued^);
      };
      let update = (action, model) =>
        Web.EvalResult.Update.update(
          ~settings=Web.Settings.Model.init,
          action,
          model,
        ).
          model;
      let rec set_18 = (e: Exp.t): Exp.t =>
        switch (e.term) {
        | Let(p, def, body) => {
            ...e,
            term: Let(p, set_18(def), set_18(body)),
          }
        | Ap(dir, f, arg) => {
            ...e,
            term: Ap(dir, f, set_18(arg)),
          }
        | Atom(Int(n)) when String.equal(Bigint.to_string(n), "18") => {
            ...e,
            term: Atom(Int(Bigint.of_int(1))),
          }
        /* No other form holds the 18. */
        | _ => e
        };
      let (page, first) = calculate(exp, Web.EvalResult.Model.init);
      let first = Option.value_exn(first);
      check(bool, "nothing to reuse", true, IncrEval.is_empty(first.prev));
      let page =
        page
        |> update(StartStreamingEval)
        |> calculate(exp)
        |> fst;
      let (post, messages) = recording_post();
      let slice = WorkerServer.run_scheduled_slice(~post);
      let has_a = page => {
        let (_, next) = calculate(set_18(exp), page);
        WorkerServer.wants_incremental(Option.value_exn(next));
      };
      /* until fib(17), over 100,000 steps, has reached the page */
      let rec drive = (page, model: WorkerServer.model) => {
        messages := [];
        let model = slice(all_due(model));
        check(
          bool,
          "fib(18) still runs",
          false,
          switch (model.runtime) {
          | Idle => true
          | Starting
          | Running(_) => false
          },
        );
        let page =
          List.fold(streams(messages^), ~init=page, ~f=(page, (_, stream)) =>
            page
            |> update(MergeStreamingEval(stream))
            |> calculate(exp)
            |> fst
          );
        has_a(page) ? page : drive(page, model);
      };
      let page = drive(page, slice(start_batch([("cell", first)])));
      let edited = set_18(exp);
      let (page, next) = calculate(edited, page);
      let next = Option.value_exn(next);
      let rerun = run_request(WorkerServer.without_unused_cache(next));
      check(bool, "steps are counted", true, next.prev.steps > 100_000);
      check(bool, "fib(17) is reused", true, Id.Map.mem(rerun.reused, fib_17_id(next.expr)));
      let fresh = {
        ...next,
        prev: IncrEval.empty,
      };
      switch (
        WorkerServer.evaluate_sync(next),
        WorkerServer.evaluate_sync(fresh),
      ) {
      | (Ok((reused, _)), Ok((scratch, _))) =>
        check(
          bool,
          "the result is that from scratch",
          true,
          Equality.semantic.exp(reused, scratch),
        )
      | (Error(_), _)
      | (_, Error(_)) => fail("evaluation failed")
      };
      /* An update of the evaluation before the edit, on its way since then */
      let late =
        update(
          MergeStreamingEval({
            completed: IncrEval.empty,
            current: None,
          }),
          page,
        );
      check(
        bool,
        "a late update leaves the cache alone",
        true,
        phys_equal(late.incr_eval, page.incr_eval),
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
      test_reuse_rule(),
      test_stream_is_due(),
      test_timeout_flushes_held_back_stream(),
      test_exception_flushes_held_back_stream(),
      test_updates_held_back_then_sent(),
      test_last_item_sends_no_update(),
      test_page_leaves_out_unused_cache(),
      test_edit_while_running_keeps_what_finished(),
      test_expensive_small_program_reuses(),
      test_cheap_small_program_skips_reuse(),
    ],
  ),
  (
    "WorkerServer encodings",
    [
      test_marshal_depth_proof(),
      test_eval_time_round_trips(),
      test_span_yojson(),
      test_isomorphic(~name="Marshal", (module WorkerServer.MarshalEncoding)),
      test_isomorphic(~name="Direct", (module WorkerServer.DirectEncoding)),
      test_isomorphic(~name="Sexp", (module WorkerServer.SexpEncoding)),
    ],
  ),
];
