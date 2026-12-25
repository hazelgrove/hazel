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
    (~key="cell", ~prev=IncrEval.empty, exp: Exp.t)
    : (WorkerServer.key, WorkerServer.Request.value) => {
  let (info_map, elab) = Test_Evaluator_Incremental.statics_and_elab(exp);
  (
    key,
    {
      expr: elab,
      eval_info_map:
        Test_Evaluator_Incremental.eval_info_of_statics(info_map, elab),
      prev,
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
let fib = "let fib = fun x -> if x < 1 then 1 else fib(x-1) + fib(x-2) in\n";
let fib_src = fib ++ "fib(19) + 1";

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

/* The worker's message loop with its two message sources, requests and
 * slices, in the test's hands, so that it can put them in any order; and the
 * clock, which stands still unless the test moves it. */
module Loop = {
  open Js_of_ocaml;

  /* Slice messages posted and not yet delivered. */
  let queued = ref(0);
  let deliver_slice: ref(unit => unit) = ref(() => ());
  let now = ref(0.);

  let make_channel = () => {
    let port1 = Js.Unsafe.obj([||]);
    deliver_slice :=
      (
        () =>
          ignore(
            Js.Unsafe.meth_call(
              port1,
              "onmessage",
              [|Js.Unsafe.inject(Js.null)|],
            ),
          )
      );
    let post = Js.wrap_callback(_ => queued := queued^ + 1);
    Js.Unsafe.obj([|
      ("port1", port1),
      (
        "port2",
        Js.Unsafe.obj([|("postMessage", Js.Unsafe.inject(post))|]),
      ),
    |]);
  };

  /* Run f with the globals a worker has. f gets a way to send a request, and
   * the messages posted to the page since it last asked. */
  let with_worker = f => {
    let posted = ref([]);
    let globals = [
      ("onmessage", Js.Unsafe.inject(Js.null)),
      (
        "performance",
        Js.Unsafe.obj([|
          (
            "now",
            Js.Unsafe.inject(
              Js.wrap_callback(_ => Js.number_of_float(now^)),
            ),
          ),
        |]),
      ),
      (
        "postMessage",
        Js.Unsafe.inject(
          Js.wrap_callback(msg => posted := [msg, ...posted^]),
        ),
      ),
      (
        "MessageChannel",
        /* a `function`, so that `new` returns the object it makes */
        Js.Unsafe.fun_call(
          Js.Unsafe.pure_js_expr(
            "(function (mk) { return function () { return mk(0); }; })",
          ),
          [|Js.Unsafe.inject(Js.wrap_callback(_ => make_channel()))|],
        ),
      ),
    ];
    let saved =
      List.map(globals, ~f=((name, _)) =>
        (name, Js.Unsafe.get(Js.Unsafe.global, name))
      );
    let set =
      List.iter(~f=((k, v)) => Js.Unsafe.set(Js.Unsafe.global, k, v));
    set(globals);
    /* those of the worker before */
    queued := 0;
    WorkerServer.install_message_handler();
    let send = (request: WorkerServer.Request.t) =>
      ignore(
        Js.Unsafe.meth_call(
          Js.Unsafe.global,
          "onmessage",
          [|
            Js.Unsafe.obj([|
              (
                "data",
                Js.Unsafe.inject(
                  WorkerServer.Active.encode_request(Evaluate(request)),
                ),
              ),
            |]),
          |],
        ),
      );
    let take_posted = () => {
      let messages =
        List.rev_map(posted^, ~f=WorkerServer.Active.decode_response);
      posted := [];
      messages;
    };
    Exn.protect(~f=() => f(~send, ~take_posted), ~finally=() => set(saved));
  };

  let run_slice = () => {
    check(int, "one slice at a time", 1, queued^);
    queued := 0;
    deliver_slice^();
  };

  /* Deliver slices until none is left, and count them. */
  let rec drain = (~ran=0, ()) =>
    if (queued^ == 0) {
      ran;
    } else {
      run_slice();
      drain(~ran=ran + 1, ());
    };

  /* Run f with this worker as the one that WorkerClient talks to. f gets a way
   * to hand the page what the worker has posted. */
  let with_client = (f: (~receive: unit => unit) => unit) =>
    with_worker((~send, ~take_posted) => {
      let set_on_request = value =>
        Js.Unsafe.set(Js.Unsafe.global, "on_worker_request", value);
      let on_request = (_, message) => {
        let WorkerServer.ClientMessage.Evaluate(request) =
          WorkerServer.Active.decode_request(message);
        send(request);
      };
      set_on_request(Js.Unsafe.inject(Js.wrap_callback(on_request)));
      let receive = () =>
        List.iter(take_posted(), ~f=message =>
          ignore(
            Js.Unsafe.meth_call(
              Web.WorkerClient.get_worker(),
              "onmessage",
              [|
                Js.Unsafe.obj([|
                  (
                    "data",
                    Js.Unsafe.inject(
                      WorkerServer.Active.encode_response(message),
                    ),
                  ),
                |]),
              |],
            ),
          )
        );
      Exn.protect(
        ~f=() => f(~receive),
        ~finally=
          () => {
            Web.WorkerClient.cancel();
            set_on_request(Js.Unsafe.inject(Js.undefined));
          },
      );
    });
};

let show_message = (msg: WorkerServer.ServerMessage.t): option(string) =>
  switch (msg) {
  | Ack({ request_id }) => Some(Printf.sprintf("ack %d", request_id))
  | ReusePlan({ request_id, _ }) =>
    Some(Printf.sprintf("plan %d", request_id))
  | Stream({ request_id, _ }) =>
    Some(Printf.sprintf("stream %d", request_id))
  | Result({ request_id, response, _ }) =>
    let value =
      switch (response) {
      | [(_, Ok(({ term: Atom(Int(n)), _ }, _)))] => Bigint.to_string(n)
      /* The test expects one integer. Whatever else a response may ever
         hold is wrong here, and this text makes the check fail. */
      | _ => "unexpected response"
      };
    Some(Printf.sprintf("result %d: %s", request_id, value));
  /* only in instrumented builds */
  | Coverage(_) => None
  };

/* The order in which a browser runs a request and the slices may not matter:
 * a request sent during an evaluation is answered, and the old one falls
 * silent, however many slices run first. */
let test_request_among_slices = (): test_case(_) =>
  test_case(
    "a request is answered however many slices run before it",
    `Quick,
    () => {
      let request_of = (request_id, src): WorkerServer.Request.t => {
        request_id,
        batch: [request(Test_Evaluator_Prelude.parse_exp(src))],
      };
      let slow = request_of(1, fib ++ "fib(9) + 1");
      let quick = request_of(2, "1 + 2");
      Loop.with_worker((~send, ~take_posted) => {
        let shown = () => List.filter_map(take_posted(), ~f=show_message);
        send(slow);
        let slices = Loop.drain();
        check(
          list(string),
          "the slow request alone",
          ["ack 1", "plan 1", "result 1: 90"],
          shown(),
        );
        check(bool, "it takes several slices", true, slices > 4);
        for (before in 0 to slices) {
          send(slow);
          for (_ in 1 to before) {
            Loop.run_slice();
          };
          ignore(take_posted());
          send(quick);
          ignore(Loop.drain());
          check(
            list(string),
            Printf.sprintf("sent after %d of %d slices", before, slices),
            /* it ends in its first slice, before a plan is due */
            ["ack 2", "result 2: 3"],
            shown(),
          );
        };
      });
    },
  );

/* A run that ends in its first slice posts its result alone. One that does not
 * posts what it will reuse first, for every cell of the batch: also for the one
 * that has finished, whose result waits, and for what is behind slow code. */
let test_plan_only_of_a_long_run = (): test_case(_) =>
  test_case(
    "what a run reuses is told ahead only if it is long",
    `Quick,
    () => {
      let edited = (~key, src) => {
        let exp = Test_Evaluator_Prelude.parse_exp(src);
        let (_, first) = request(exp);
        switch (WorkerServer.evaluate_sync(first)) {
        | Ok((_, { incr_eval, _ })) =>
          request(
            ~key,
            /* as if the run before had been expensive: the cost gate */
            ~prev={
              ...incr_eval,
              steps: WorkerServer.incremental_min_prev_steps,
            },
            Test_Evaluator_Incremental.replace_int_lit(
              ~from=77,
              ~to_=78,
              exp,
            ),
          )
        | Error(_) => fail("evaluation failed")
        };
      };
      let quick =
        edited(~key="quick", "let a = 1 + 2 in let k = 77 in (a, k)");
      let slow =
        edited(
          ~key="slow",
          fib
          ++ "let s = fib(77 - 68) in let b = 3 + 4 in let c = b + 5 in (s, c)",
        );
      let definition = (n, (_, value): (_, WorkerServer.Request.value)) =>
        Exp.rep_id(
          Test_Evaluator_Incremental.nth_top_level_rhs(n, value.expr),
        );
      Loop.with_worker((~send, ~take_posted) => {
        let plans = batch => {
          send({
            request_id: 1,
            batch,
          });
          ignore(Loop.drain());
          List.filter_map(take_posted(), ~f=msg =>
            switch (msg) {
            | WorkerServer.ServerMessage.ReusePlan({ initial, _ }) =>
              Some(initial)
            | Ack(_)
            | Stream(_)
            | Result(_)
            | Coverage(_) => None
            }
          );
        };
        check(int, "none for a short run", 0, List.length(plans([quick])));
        switch (plans([quick, slow])) {
        | [[("quick", of_quick), ("slow", of_slow)]] =>
          let has = (plan: EvaluatorState.incr_eval, id) =>
            Id.Map.mem(plan.entries, id);
          check(
            list(bool),
            "the finished cell's a, and behind the slow s the b and c",
            [true, false, true, true],
            [
              has(of_quick, definition(0, quick)),
              has(of_slow, definition(1, slow)),
              has(of_slow, definition(2, slow)),
              has(of_slow, definition(3, slow)),
            ],
          );
        | _ => fail("expected one plan, for both cells in their order")
        };
      });
    },
  );

/* The keys streamed and the results, each with the time since the batch
 * began, when a slice takes 100 ms. */
let streamed = (batch): list((int, string)) =>
  Loop.with_worker((~send, ~take_posted) => {
    Loop.now := 0.;
    send({
      request_id: 1,
      batch,
    });
    /* the start of the batch */
    Loop.run_slice();
    let rec go = acc => {
      let acc =
        acc
        @ List.filter_map(take_posted(), ~f=msg =>
            switch (msg) {
            | WorkerServer.ServerMessage.Stream({ key, _ }) =>
              Some((Float.to_int(Loop.now^), key))
            | Result(_) => Some((Float.to_int(Loop.now^), "result"))
            | Ack(_)
            | ReusePlan(_)
            | Coverage(_) => None
            }
          );
      if (Loop.queued^ == 0) {
        acc;
      } else {
        Loop.now := Loop.now^ +. 100.;
        Loop.run_slice();
        go(acc);
      };
    };
    go([]);
  });

let test_streams_when_due = (): test_case(_) =>
  test_case(
    "a long evaluation streams after half a second, then every second",
    `Quick,
    () => {
      let posts =
        streamed([
          request(Test_Evaluator_Prelude.parse_exp(fib ++ "fib(14)")),
        ]);
      check(
        list(pair(int, string)),
        "the first three",
        [(500, "cell"), (1500, "cell"), (2500, "cell")],
        List.take(posts, 3),
      );
      check(
        option(string),
        "and at the end the result",
        Some("result"),
        Option.map(List.last(posts), ~f=snd),
      );
    },
  );

/* An exercise's cells go to the worker together, and all their results come
 * back together. */
let test_finished_item_streams_with_the_next = (): test_case(_) =>
  test_case(
    "a finished cell is shown while the next one runs",
    `Quick,
    () => {
      let posts =
        streamed([
          request(
            ~key="quick",
            Test_Evaluator_Prelude.parse_exp(
              "let f = fun x -> x + 1 in f(1)",
            ),
          ),
          request(
            ~key="slow",
            Test_Evaluator_Prelude.parse_exp(fib ++ "fib(12)"),
          ),
        ]);
      check(
        list(pair(int, string)),
        "both stream when the first is due, the quick one once",
        [(500, "quick"), (500, "slow"), (1500, "slow")],
        List.take(posts, 3),
      );
    },
  );

/* A failed item's result has none of its state: what it did reaches the page
 * only as a stream. */
let test_failed_item_streams = (): test_case(_) =>
  test_case(
    "what a failed cell did is streamed, however short it ran",
    `Quick,
    () => {
      let (key, value) =
        request(Test_Evaluator_Prelude.parse_exp(fib ++ "fib(3)"));
      /* a call that no program can write, once fib is done */
      let expr =
        Exp.fresh(
          Tuple([
            Unlabeled(value.expr),
            Unlabeled(
              Exp.fresh(
                Ap(
                  Forward,
                  Exp.fresh(BuiltinFun("no such builtin")),
                  Exp.fresh(Tuple([])),
                ),
              ),
            ),
          ]),
        );
      check(
        list(string),
        "its values, then the failure",
        ["cell", "result"],
        List.map(
          streamed([
            (
              key,
              {
                ...value,
                expr,
              },
            ),
          ]),
          ~f=snd,
        ),
      );
    },
  );

/* An uncaught exception escaping a slice must not leave slice_already_scheduled
 * stuck true and wedge all subsequent requests. */
let test_slice_exception_recovers = (): test_case(_) =>
  test_case(
    "worker schedules the next request after an exception in a slice",
    `Quick,
    () =>
    Loop.with_worker((~send, ~take_posted) => {
      open Js_of_ocaml;
      let req1: WorkerServer.Request.t = {
        request_id: 1,
        batch: [request(Test_Evaluator_Prelude.parse_exp("1 + 2"))],
      };
      let req2: WorkerServer.Request.t = {
        request_id: 2,
        batch: [request(Test_Evaluator_Prelude.parse_exp("3 + 4"))],
      };
      send(req1);
      ignore(take_posted());
      let orig_post = Js.Unsafe.get(Js.Unsafe.global, "postMessage");
      Js.Unsafe.set(
        Js.Unsafe.global,
        "postMessage",
        Js.Unsafe.inject(Js.wrap_callback(_ => failwith("boom"))),
      );
      let threw =
        /* the start of the batch, and its evaluation, which posts */
        try(
          {
            Loop.run_slice();
            Loop.run_slice();
            false;
          }
        ) {
        | _ => true
        };
      Js.Unsafe.set(Js.Unsafe.global, "postMessage", orig_post);
      check(bool, "a slice threw", true, threw);
      send(req2);
      ignore(Loop.drain());
      let shown = List.filter_map(take_posted(), ~f=show_message);
      check(
        list(string),
        "second request completes",
        ["ack 2", "result 2: 7"],
        shown,
      );
    })
  );

/* Yielding completions must drop transient evaluator state (obs_trace) before
 * posting the result, matching evaluate_sync. */
let test_yielding_clears_transient = (): test_case(_) =>
  test_case("yielding completion clears transient obs_trace", `Quick, () =>
    Loop.with_worker((~send, ~take_posted) => {
      let expr = Test_Evaluator_Prelude.parse_exp("let x = 1 + 2 in x");
      let eval_info_map: EvalInfo.t = {
        ...EvalInfo.empty,
        targets:
          Util.Id.Map.singleton(Exp.rep_id(expr), Sample.empty_capture_spec),
      };
      send({
        request_id: 1,
        batch: [
          (
            "cell",
            {
              expr,
              eval_info_map,
              prev: IncrEval.empty,
            },
          ),
        ],
      });
      ignore(Loop.drain());
      let trace_len =
        List.find_map(take_posted(), ~f=msg =>
          switch (msg) {
          | WorkerServer.ServerMessage.Result({
              response: [("cell", Ok((_, state)))],
              _,
            }) =>
            Some(List.length(Util.JoinList.to_list(state.obs_trace)))
          | _ => None
          }
        );
      check(
        option(int),
        "obs_trace is cleared before posting Result",
        Some(0),
        trace_len,
      );
    })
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
    "WorkerServer message loop",
    [
      test_request_among_slices(),
      test_plan_only_of_a_long_run(),
      test_streams_when_due(),
      test_finished_item_streams_with_the_next(),
      test_failed_item_streams(),
      test_slice_exception_recovers(),
      test_yielding_clears_transient(),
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
