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

/* A request for [exp], keyed [key] in document [doc]. */
let request =
    (~key: WorkerServer.key="cell", ~doc="", exp: Exp.t)
    : (WorkerServer.key, WorkerServer.Request.value) => {
  let (info_map, elab) = Test_Evaluator_Incremental.statics_and_elab(exp);
  (
    key,
    {
      expr: elab,
      eval_info_map:
        Test_Evaluator_Incremental.eval_info_of_statics(info_map),
      doc,
    },
  );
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

let program = n =>
  "let f = fun n -> n * 2 in let xs = [1, 2, 3] in (f("
  ++ string_of_int(n)
  ++ "), xs)";

/* One run as the worker does it. */
let run_held = ((key, v: WorkerServer.Request.value)) =>
  WorkerServer.Held.keep(
    ~doc=v.doc,
    key,
    WorkerServer.evaluate_sync(
      ~prev=WorkerServer.Held.find(~doc=v.doc, key),
      v,
    ),
  );

let result_of = (r: WorkerServer.Response.value) =>
  switch (r) {
  | Ok((result, _)) => result
  | Error(_) => fail("the run failed")
  };

let nothing_held = (~doc="", key) =>
  phys_equal(WorkerServer.Held.find(~doc, key), IncrEval.empty);

let test_held_by_key = () =>
  test_case(
    "the worker keeps each key's cache",
    `Quick,
    () => {
      WorkerServer.Held.clear();
      check(bool, "nothing is held at first", true, nothing_held("a"));
      switch (run_held(request(~key="a", parse(program(10))))) {
      | Ok((_, state)) =>
        check(
          bool,
          "the answer leaves the cache out",
          true,
          phys_equal(state.incr_eval, IncrEval.empty),
        )
      | Error(_) => fail("the run failed")
      };
      check(bool, "the next run gets the cache", false, nothing_held("a"));
      check(bool, "another key gets none", true, nothing_held("b"));
    },
  );

let test_held_by_document = () =>
  test_case(
    "each document keeps its own cache under the same key",
    `Quick,
    () => {
      WorkerServer.Held.clear();
      let _ =
        run_held(request(~key="", ~doc="scratch:A", parse(program(10))));
      let held_a = WorkerServer.Held.find(~doc="scratch:A", "");
      check(
        bool,
        "slide B does not get slide A's cache",
        true,
        nothing_held(~doc="scratch:B", ""),
      );
      let _ =
        run_held(request(~key="", ~doc="scratch:B", parse(program(20))));
      check(
        bool,
        "back on slide A, its own cache is still held",
        true,
        phys_equal(WorkerServer.Held.find(~doc="scratch:A", ""), held_a),
      );
    },
  );

/* Uses an id-preserving edit: re-parsing would mint fresh ids, leaving
 * nothing in the held cache to reuse. */
let test_held_same_result = () =>
  test_case(
    "an edit reuses the held cache and gives the same result",
    `Quick,
    () => {
      WorkerServer.Held.clear();
      let exp1 = parse("let x = 1 + 2 in let y = x + 10 in y + 7");
      let _ = run_held(request(~key="a", exp1));
      let exp2 = set_addend(2, exp1);
      check(
        bool,
        "the held cache has something to reuse for the edit",
        true,
        Test_Evaluator_Incremental.has_reuse(
          Test_Evaluator_Incremental.rerun(
            ~prev=WorkerServer.Held.find(~doc="", "a"),
            exp2,
          ),
        ),
      );
      let held = result_of(run_held(request(~key="a", exp2)));
      let fresh =
        result_of(
          WorkerServer.evaluate_sync(
            ~prev=IncrEval.empty,
            snd(request(exp2)),
          ),
        );
      check(
        bool,
        "the same as a fresh run",
        true,
        Exp.fast_equal(held, fresh),
      );
    },
  );

let test_held_dropped_on_failure = () =>
  test_case(
    "a failed run keeps nothing",
    `Quick,
    () => {
      WorkerServer.Held.clear();
      let _ = run_held(request(~key="a", parse(program(10))));
      let _ =
        WorkerServer.Held.keep(~doc="", "a", Error(ProgramResult.Timeout));
      check(bool, "no cache after a failure", true, nothing_held("a"));
    },
  );

/* nothing_held asks Held.find, which counts as a use of a held key: the
   checks below are ordered with that in mind. */
let test_held_bound = () =>
  test_case(
    "past max_keys, a new key takes the place of the least recently used",
    `Quick,
    () => {
      WorkerServer.Held.clear();
      let response =
        WorkerServer.evaluate_sync(
          ~prev=IncrEval.empty,
          snd(request(parse(program(10)))),
        );
      let keep = key =>
        ignore(WorkerServer.Held.keep(~doc="", key, response));
      let max = WorkerServer.Held.max_keys;
      for (i in 1 to max) {
        keep(string_of_int(i));
      };
      /* re-keeping key 1 makes it the most recent, and evicts nothing;
         key 2 is now the least recently used */
      keep("1");
      keep("one more");
      check(
        bool,
        "a new key past the bound is held",
        false,
        nothing_held("one more"),
      );
      check(
        bool,
        "the least recently used is dropped",
        true,
        nothing_held("2"),
      );
      check(
        bool,
        "and every other key is still held",
        true,
        List.for_all(List.init(max, ~f=i => string_of_int(i + 1)), ~f=key =>
          String.equal(key, "2") || !nothing_held(key)
        ),
      );
    },
  );

let test_held_bound_spares_document_in_use = () =>
  test_case(
    "the document in use keeps its caches when the table is full",
    `Quick,
    () => {
      WorkerServer.Held.clear();
      let response =
        WorkerServer.evaluate_sync(
          ~prev=IncrEval.empty,
          snd(request(parse(program(10)))),
        );
      let keep = (~doc, key) =>
        ignore(WorkerServer.Held.keep(~doc, key, response));
      let max = WorkerServer.Held.max_keys;
      /* the document in use ran first, so its caches are the oldest */
      keep(~doc="in use", "a");
      keep(~doc="in use", "b");
      for (i in 1 to max - 2) {
        keep(~doc="other", string_of_int(i));
      };
      let doc = "in use";
      let batch =
        List.map(["c", "a", "b"], ~f=key =>
          request(~doc, ~key, parse(program(10)))
        );
      WorkerServer.Held.touch_batch(batch);
      keep(~doc, "c");
      check(
        bool,
        "a survives c before a starts",
        false,
        nothing_held(~doc, "a"),
      );
      keep(~doc, "a");
      check(
        bool,
        "b survives c and a before b starts",
        false,
        nothing_held(~doc, "b"),
      );
      keep(~doc, "b");
      check(
        bool,
        "its held keys survive its new key",
        true,
        List.for_all(["a", "b", "c"], ~f=key =>
          !nothing_held(~doc="in use", key)
        ),
      );
      check(
        bool,
        "another document's oldest cache made room",
        true,
        nothing_held(~doc="other", "1"),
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
        doc: "",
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
  doc: "",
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

/* The cost gate: a request takes the incremental path when its program is
 * large or its previous evaluation was expensive. Uses id-preserving edits —
 * re-parsing would mint fresh ids and nothing could be reused regardless of
 * the gate. */
let run_request = (~prev=IncrEval.empty, value) => {
  switch (WorkerServer.start_evaluation(~prev, value)) {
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

let run = (~prev=?, exp) => run_request(~prev?, snd(request(exp)));

/* Id of the fib(17) call after elaboration. */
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

/* The bug report's program, which had 19 for the 17: this is just over the
   threshold. */
let fib_src = "let fib = fun x -> if x < 1 then 1 else fib(x-1) + fib(x-2) in\nfib(17) + 1";

/* Crossing 100,000 steps for real takes over half a second. The quick test
   below gives the same edit costs on both sides of that boundary. */
let test_expensive_small_program_reuses = (): test_case(_) =>
  test_case(
    "an expensive small program reuses its last evaluation",
    `Slow,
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
      let incr1 = run_request(req1);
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
      let (_, req2) = request(exp2);
      let fib_id = fib_17_id(req2.expr);
      let incr2 = run_request(~prev=incr1, req2);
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
      let threshold = WorkerServer.incremental_min_prev_steps;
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

let test_slide_requests = (kind, pad): test_case(_) =>
  test_case(
    kind ++ " requests keep Scratch and Documentation caches separate",
    `Quick,
    () => {
      /* Give both stores the very same slide, including its editor IDs. */
      let m: Web.ScratchMode.Model.t = {
        current: 0,
        scratchpads: [pad()],
      };
      let batch = model =>
        Web.WorkerClient.For_tests.capture_batch(() =>
          ignore(
            Web.Editors.Update.calculate(
              ~settings=CoreSettings.on,
              ~autoprobe_mode=Haz3lcore.AutoProbe.Off,
              ~is_edited=true,
              ~schedule_action=_ => (),
              model,
            ),
          )
        );
      let scratch = batch(Scratch(m));
      let docs = batch(Documentation(m));
      check(bool, "queued a request", false, List.is_empty(scratch));
      check(
        list(string),
        "same cell keys",
        List.map(scratch, ~f=fst),
        List.map(docs, ~f=fst),
      );
      List.iter2_exn(scratch, docs, ~f=((key, a), (_, b)) => {
        check(
          bool,
          "distinct stores for " ++ key,
          false,
          String.equal(a.doc, b.doc),
        )
      });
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
      test_marshal_depth_proof(),
      test_eval_time_round_trips(),
      test_span_yojson(),
      test_isomorphic(~name="Marshal", (module WorkerServer.MarshalEncoding)),
      test_isomorphic(~name="Direct", (module WorkerServer.DirectEncoding)),
      test_isomorphic(~name="Sexp", (module WorkerServer.SexpEncoding)),
    ],
  ),
  (
    "WorkerServer held cache",
    [
      test_held_by_key(),
      test_held_by_document(),
      test_held_same_result(),
      test_held_dropped_on_failure(),
      test_held_bound(),
      test_held_bound_spares_document_in_use(),
      test_slide_requests("code", () =>
        Web.ScratchMode.Scratchpad.blank_code("Intro")
      ),
      test_slide_requests("derivation", () =>
        Web.ScratchMode.Scratchpad.blank_drv(
          ~settings=CoreSettings.on,
          "Intro",
        )
      ),
    ],
  ),
];
