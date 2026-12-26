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
    final_streams: [],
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

/* The incremental cache stays in the worker (WorkerServer.Held): a finished
   run's cache is kept by key and the answer leaves it out, and a request
   with use_held_prev evaluates against what is kept. */
let request_of = text => {
  switch (Haz3lcore.PersistentZipper.parse_text(~source="t", ~root=Exp, text)) {
  | None => fail("did not parse")
  | Some(z) =>
    let Haz3lcore.MakeTerm.{ term, _ } =
      Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp);
    let (info_map, elab) =
      Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
    WorkerServer.Request.{
      expr: elab,
      eval_info_map:
        EvalInfo.of_info_map(
          ~probe_all=false,
          ~targets=Id.Map.empty,
          info_map,
        ),
      prev: IncrEval.empty,
      use_held_prev: true,
      foreign: [],
      foreign_version: 0,
    };
  };
};

let program = n =>
  "let f = fun n -> n * 2 in let xs = [1, 2, 3] in (f("
  ++ string_of_int(n)
  ++ "), xs)";

/* One run as the worker does it: resolve the held cache, evaluate, keep. */
let run = (key, v) =>
  WorkerServer.Held.keep(
    key,
    WorkerServer.evaluate_sync(WorkerServer.Held.resolve(key, v)),
  );

let result_of = (r: WorkerServer.Response.value) =>
  switch (r) {
  | Ok((result, _)) => result
  | Error(_) => fail("the run failed")
  };

let test_held_by_key = () =>
  test_case(
    "the worker keeps each key's cache",
    `Quick,
    () => {
      WorkerServer.Held.clear();
      let v = request_of(program(10));
      check(
        bool,
        "nothing is held at first",
        true,
        phys_equal(WorkerServer.Held.resolve("a", v).prev, IncrEval.empty),
      );
      switch (run("a", v)) {
      | Ok((_, state)) =>
        check(
          bool,
          "the answer leaves the cache out",
          true,
          phys_equal(state.incr_eval, IncrEval.empty),
        )
      | Error(_) => fail("the run failed")
      };
      check(
        bool,
        "the next run gets the cache",
        false,
        phys_equal(WorkerServer.Held.resolve("a", v).prev, IncrEval.empty),
      );
      check(
        bool,
        "another key gets none",
        true,
        phys_equal(WorkerServer.Held.resolve("b", v).prev, IncrEval.empty),
      );
      check(
        bool,
        "a request that passes its own prev keeps it",
        true,
        phys_equal(
          WorkerServer.Held.resolve(
            "a",
            {
              ...v,
              use_held_prev: false,
            },
          ).
            prev,
          IncrEval.empty,
        ),
      );
    },
  );

/* (^ticket(1071)) The program's queries read foreign data, and the worker
   has no store of its own: each request carries the editor's, and a cache
   kept from before a write to it is not used, since it may hold a query's
   old answer. */
let test_held_foreign = () =>
  test_case(
    "the worker takes the editor's foreign store, and a write drops its cache",
    `Quick,
    () => {
      WorkerServer.Held.clear();
      let v = request_of(program(10));
      let three = IdTagged.FreshGrammar.Exp.int(3);
      let entry = ("tape", three);
      let _ =
        run(
          "a",
          {
            ...v,
            foreign: [entry],
            foreign_version: 1,
          },
        );
      check(
        bool,
        "the worker's store holds the editor's entry",
        true,
        switch (ForeignStore.find("tape")) {
        | Some(x) => Exp.fast_equal(x, three)
        | None => false
        },
      );
      check(
        bool,
        "no write since: the cache is used",
        false,
        phys_equal(
          WorkerServer.Held.resolve(
            "a",
            {
              ...v,
              foreign: [entry],
              foreign_version: 1,
            },
          ).
            prev,
          IncrEval.empty,
        ),
      );
      check(
        bool,
        "a write since: the cache is not used",
        true,
        phys_equal(
          WorkerServer.Held.resolve(
            "a",
            {
              ...v,
              foreign: [entry],
              foreign_version: 2,
            },
          ).
            prev,
          IncrEval.empty,
        ),
      );
    },
  );

let test_held_same_result = () =>
  test_case(
    "a held cache gives the same result",
    `Quick,
    () => {
      WorkerServer.Held.clear();
      let _ = run("a", request_of(program(10)));
      let edited = request_of(program(11));
      let held = result_of(run("a", edited));
      let fresh =
        result_of(
          WorkerServer.evaluate_sync({
            ...edited,
            use_held_prev: false,
          }),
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
      let v = request_of(program(10));
      let _ = run("a", v);
      let _ = WorkerServer.Held.keep("a", Error(ProgramResult.Timeout));
      check(
        bool,
        "no cache after a failure",
        true,
        phys_equal(WorkerServer.Held.resolve("a", v).prev, IncrEval.empty),
      );
    },
  );

/* Responses are shared like requests (WorkerServer.share_response on the
   worker, WorkerClient.unshare on the client), over the active encoding and
   structuredClone as on the real boundary. The two tables live in one JS
   runtime here. */
let shared_rt = (msg: WorkerServer.ServerMessage.t) => {
  module M = WorkerServer.MarshalEncoding;
  let w = M.encode_response(WorkerServer.share_response(msg));
  let w = structured_clone(w);
  (String.length(Obj.magic(w): string), M.decode_response(w));
};
let reset_sharing = () => {
  Util.ShareCodec.Client.reset();
  Util.ShareCodec.Worker.reset();
  WorkerServer.response_reset := true;
  Web.WorkerClient.awaiting_response_reset := false;
};
let result_exp = (msg: WorkerServer.ServerMessage.t): Exp.t =>
  switch (msg) {
  | WorkerServer.ServerMessage.Result({
      response: [("cell", Ok((e, _))), ..._],
      _,
    }) => e
  | _ => fail("not a result")
  };
let unshared = (wire: WorkerServer.ServerMessage.t) =>
  switch (Web.WorkerClient.unshare(wire)) {
  | Some(Ok(msg)) => msg
  | Some(Error ()) => fail("unshare: unknown reference")
  | None => fail("unshare: ignored")
  };
let a_result = (~id: int, e: Exp.t): WorkerServer.ServerMessage.t =>
  WorkerServer.ServerMessage.Result({
    request_id: id,
    response: [("cell", Ok((e, EvaluatorState.empty)))],
    eval_time,
    final_streams: [],
  });

let test_shared_responses = (): test_case(_) =>
  test_case(
    "Shared responses: round trip, and an unchanged result is small and shared",
    `Quick,
    () => {
      reset_sharing();
      let e = Test_ShareCodec.elab(Test_ShareCodec.program(40));
      let (first, wire1) = shared_rt(a_result(~id=1, e));
      let (second, wire2) = shared_rt(a_result(~id=2, e));
      check(
        bool,
        "the first resets the client's table",
        true,
        switch (wire1) {
        | WorkerServer.ServerMessage.Shared(true, _) => true
        | _ => false
        },
      );
      let e1 = result_exp(unshared(wire1));
      let e2 = result_exp(unshared(wire2));
      check(bool, "the result arrives", true, Util.ValueHash.same(e, e1));
      check(bool, "the second is much smaller", true, second * 5 < first);
      check(
        bool,
        "and is the very value received",
        true,
        phys_equal(e1, e2),
      );
    },
  );

let test_shared_response_recovery = (): test_case(_) =>
  test_case(
    "Shared responses: a value the client lost is an error, then ignored until the worker resets",
    `Quick,
    () => {
      reset_sharing();
      let e = Test_ShareCodec.elab(Test_ShareCodec.program(10));
      ignore(unshared(snd(shared_rt(a_result(~id=1, e)))));
      Util.ShareCodec.Worker.reset(); /* the client's table is lost */
      let after = snd(shared_rt(a_result(~id=2, e)));
      check(
        bool,
        "an error",
        true,
        Poly.equal(Web.WorkerClient.unshare(after), Some(Error())),
      );
      let stale = snd(shared_rt(a_result(~id=3, e)));
      check(
        bool,
        "the rest is ignored",
        true,
        Option.is_none(Web.WorkerClient.unshare(stale)),
      );
      WorkerServer.response_reset := true; /* ResetResponses */
      let fresh = snd(shared_rt(a_result(~id=4, e)));
      check(
        bool,
        "after the reset, whole again",
        true,
        Util.ValueHash.same(e, result_exp(unshared(fresh))),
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
        use_held_prev: false,
        foreign: [],
        foreign_version: 0,
      };
      let replies = ref([]);
      let callbacks = (caller): Web.WorkerClient.callbacks => {
        on_result: (~final_streams as _, r) =>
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
      merged.on_result(~final_streams=[], [("impl", ok), ("hidden", ok)]);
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
  use_held_prev: false,
  foreign: [],
  foreign_version: 0,
};

let logging_callbacks =
    (log: ref(list((string, string, string))), caller)
    : Web.WorkerClient.callbacks => {
  let keys = items => List.map(items, ~f=fst);
  let note = (kind, key) => log := log^ @ [(caller, kind, key)];
  {
    on_result: (~final_streams as _, r) =>
      List.iter(keys(r), ~f=note("result")),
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
  callbacks.on_result(
    ~final_streams=[],
    List.map(keys, ~f=key => (key, ok)),
  );
  callbacks.on_timeout(List.map(keys, ~f=key => (key, supersede_value())));
  callbacks.on_ack(List.map(keys, ~f=key => (key, IncrEval.empty)));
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
      cb_c.on_result(
        ~final_streams=[],
        [("x", ok), ("y", ok), ("z", ok)],
      );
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
      use_held_prev: false,
      foreign: [],
      foreign_version: 0,
    },
  );
};

/* The worker's reuse plan for a request, and the cache its evaluation leaves. */
let run = (~prev=?, exp: Exp.t) => {
  let item = request(~prev?, exp);
  let (_, plan) = WorkerServer.predict_reuse_for_request(item);
  switch (WorkerServer.evaluate_sync(snd(item))) {
  | Ok((_, state)) => (plan, state.incr_eval)
  | Error(_) => fail("evaluation failed")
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
      let (plan1, incr1) = run(exp1);
      check(
        bool,
        "cold run has nothing to reuse",
        true,
        IncrEval.is_empty(plan1),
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
      let (plan2, incr2) = run(~prev=incr1, exp2);
      check(
        bool,
        "the reuse plan includes fib(19)",
        true,
        Id.Map.mem(plan2.entries, fib_id),
      );
      /* replayed entries carry their steps, so the gate stays on */
      check(int, "cost survives reuse", cold_steps, incr2.steps);

      let exp3 = set_addend(3, exp2);
      let (plan3, _) = run(~prev=incr2, exp3);
      check(
        bool,
        "and the next edit reuses fib(19) again",
        true,
        Id.Map.mem(plan3.entries, fib_id),
      );
    },
  );

let test_cheap_small_program_skips_prepass = (): test_case(_) =>
  test_case(
    "a cheap small program still evaluates from scratch",
    `Quick,
    () => {
      let exp1 =
        Test_Evaluator_Prelude.parse_exp(
          "let x = 1 + 2 in let y = x + 10 in y + 7",
        );
      let (_, incr1) = run(exp1);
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
          Test_Evaluator_Incremental.reuse_plan(~prev=incr1, exp2),
        ),
      );
      let (plan2, _) = run(~prev=incr1, exp2);
      check(
        bool,
        "the worker skips the pre-pass anyway",
        true,
        IncrEval.is_empty(plan2),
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
      test_cheap_small_program_skips_prepass(),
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
      test_shared_responses(),
      test_shared_response_recovery(),
    ],
  ),
  (
    "WorkerServer held cache",
    [
      test_held_by_key(),
      test_held_same_result(),
      test_held_foreign(),
      test_held_dropped_on_failure(),
    ],
  ),
];
