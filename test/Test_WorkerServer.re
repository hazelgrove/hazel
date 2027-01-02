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
        owners: [("hidden", 1), ("impl", 1)],
      };
      let (batch, merged, _) =
        Web.WorkerClient.supersede(
          Some(prev),
          ~request_id=2,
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
  owners: List.map(keys, ~f=key => (key, id)),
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
      let (_, merged, _) =
        Web.WorkerClient.supersede(
          Some(prev),
          ~request_id=2,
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
      let (b0, c0, _) =
        Web.WorkerClient.supersede(None, ~request_id=2, batch, fresh);
      check(list(string), "no prev: batch", ["a", "b"], keys(b0));
      fire_all(c0, ["a"]);
      /* the new batch covers every old key: old callbacks are dropped */
      let prev = latest_of(1, ["a"], logging_callbacks(log, "old"));
      let (b1, c1, _) =
        Web.WorkerClient.supersede(Some(prev), ~request_id=2, batch, fresh);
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
      let (batch_b, cb_b, owners_b) =
        Web.WorkerClient.supersede(
          Some(a),
          ~request_id=2,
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
        owners: owners_b,
      };
      let (batch_c, cb_c, owners_c) =
        Web.WorkerClient.supersede(
          Some(b),
          ~request_id=3,
          [("z", supersede_value())],
          logging_callbacks(log, "C"),
        );
      check(
        list(pair(string, int)),
        "owners follow each key's original request",
        [("z", 3), ("y", 2), ("x", 1)],
        owners_c,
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

/* Navigation can drop a derivation from a batch that also carries work for
   other slides. Retaining keys must preserve each callback's original owner. */
let retain_law = {
  module Client = Web.WorkerClient;
  let cases =
    QCheck.make(
      ~print=QCheck.Print.list(QCheck.Print.bool),
      QCheck.Gen.(list_size(0 -- 6, bool)),
    );
  let holds = flags => {
    let log = ref([]);
    let keys =
      List.mapi([true, false, ...flags], ~f=(i, keep) =>
        (Int.to_string(i), keep)
      );
    let kept =
      List.filter_map(keys, ~f=((key, keep)) => keep ? Some(key) : None);
    let prev =
      latest_of(-1, List.map(keys, ~f=fst), logging_callbacks(log, "old"));
    let (batch, callbacks, owners) =
      Client.supersede(
        Some(prev),
        ~request_id=2,
        [("new", supersede_value())],
        logging_callbacks(log, "new"),
      );
    let before: Client.latest = {
      ...prev,
      request: {
        ...prev.request,
        batch,
      },
      callbacks,
      owners,
    };
    Client.cancel();
    Client.latest_request := Some(before);
    Exn.protect(
      ~finally=Client.cancel,
      ~f=() => {
        let expected = ["new", ...kept];
        Client.retain(key => List.mem(expected, key, ~equal=String.equal));
        let after = Option.value_exn(Client.latest_request^);
        let actual = List.map(after.request.batch, ~f=fst);
        let expected_owners =
          List.map(expected, ~f=key =>
            (key, String.equal(key, "new") ? 2 : (-1))
          );
        fire_all(after.callbacks, actual);
        let events =
          List.concat_map(actual, ~f=key =>
            List.map(["ack", "result", "stream", "timeout"], ~f=kind =>
              (String.equal(key, "new") ? "new" : "old", kind, key)
            )
          );
        after.request.request_id != before.request.request_id
        && List.equal(String.equal, actual, expected)
        && List.equal(
             Tuple2.equal(~eq1=String.equal, ~eq2=Int.equal),
             after.owners,
             expected_owners,
           )
        && Poly.equal(
             List.sort(log^, ~compare=Poly.compare),
             List.sort(events, ~compare=Poly.compare),
           );
      },
    );
  };
  QuickAndSlow.law(
    ~quick=8,
    ~count=40,
    "retaining keys preserves their callbacks",
    cases,
    holds,
  );
};

let test_supersede_drops_unowned_keys = () =>
  test_case(
    "supersede carries only keys whose cells still own their request",
    `Quick,
    () => {
      let log = ref([]);
      let a =
        latest_of(
          1,
          ["prelude", "lemmas", "theorem"],
          logging_callbacks(log, "A"),
        );
      let (batch_b, _, owners_b) =
        Web.WorkerClient.supersede(
          ~keep=
            (key, owner_id) => String.equal(key, "prelude") && owner_id == 1,
          Some(a),
          ~request_id=2,
          [("lemmas", supersede_value())],
          logging_callbacks(log, "B"),
        );
      check(
        list(string),
        "only owned keys ride along",
        ["lemmas", "prelude"],
        List.map(batch_b, ~f=fst),
      );
      check(
        list(pair(string, int)),
        "carried prelude keeps original owner",
        [("lemmas", 2), ("prelude", 1)],
        owners_b,
      );
    },
  );

let test_retain_empty_keeps_unrelated_owners = () =>
  test_case(
    "dropping all keys in retain abandons only that batch's owners",
    `Quick,
    () => {
      module Client = Web.WorkerClient;
      Client.cancel();
      let other_id = Client.new_request_id();
      let dropped_id = Client.new_request_id();
      let log = ref([]);
      Client.latest_request :=
        Some(latest_of(dropped_id, ["drv"], logging_callbacks(log, "drv")));
      Exn.protect(
        ~finally=Client.cancel,
        ~f=() => {
          Client.retain(_ => false);
          check(
            bool,
            "batch cleared",
            true,
            Option.is_none(Client.latest_request^),
          );
          check(
            bool,
            "dropped batch owner is abandoned",
            true,
            Client.is_abandoned(dropped_id),
          );
          check(
            bool,
            "unrelated live owner stays un-abandoned",
            false,
            Client.is_abandoned(other_id),
          );
        },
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
      let (batch, cb, _) =
        Web.WorkerClient.supersede(
          Web.WorkerClient.latest_request^,
          ~request_id=2,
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

let tests = [
  (
    "WorkerClient",
    [
      test_supersede_keeps_other_keys(),
      test_supersede_routes_all_callbacks(),
      test_supersede_nothing_to_carry(),
      test_supersede_twice(),
      test_supersede_drops_unowned_keys(),
      test_retain_empty_keeps_unrelated_owners(),
      test_cancel_drops_in_flight(),
    ]
    @ retain_law,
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
];
