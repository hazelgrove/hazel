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
let structured_clone: 'a. 'a => 'a =
  x =>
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
      | WorkerServer.ServerMessage.Result({eval_time: span, _}) =>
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

/* streams and the reuse plan ship only what the main thread reads: entry
   keys, [seq] and states; the reuse payload stays in the worker */
let test_slim_entries = (): test_case(_) =>
  test_case(
    "slimmed entries keep keys and order, drop the payload",
    `Quick,
    () => {
      let id = Util.Id.mk();
      let entry: IncrEval.entry(EvaluatorState.t) = {
        prev_elab: parse("1 + 2"),
        prev_reuse_map: IncrEval.empty_reuse_map,
        prev_probe_targets: EvalInfo.ProbeTargets(SubexpProbeTargets.empty),
        value: parse("3"),
        state: EvaluatorState.empty,
        seq: 7,
      };
      let slim =
        WorkerServer.slim_entries(
          IncrEval.add_entry(id, entry, IncrEval.empty),
        );
      switch (Util.Id.Map.find(slim.entries, id)) {
      | None => fail("entry dropped")
      | Some(e) =>
        check(int, "seq kept", 7, e.seq);
        check(
          bool,
          "value dropped",
          true,
          Poly.equal(e.value.term, EmptyHole),
        );
        check(
          bool,
          "elab dropped",
          true,
          Poly.equal(e.prev_elab.term, EmptyHole),
        );
      };
    },
  );

/* a request value for the supersede tests, which never evaluate it */
let supersede_value = (): WorkerServer.Request.value => {
  let slot: EvalPieces.slot = {
    key: Whole(Util.Id.invalid),
    hash: (0, 0, 0),
  };
  {
    program: {
      layout: Whole(slot),
      pieces: [],
    },
    prev: UseResident,
    stream: Full,
  };
};

/* A request that covers only some keys must not drop the rest of the one in
 * flight: Next onto a task slide re-requested YourImpl alone, and HiddenTests
 * never got its result. */
let test_supersede_keeps_other_keys = () =>
  test_case(
    "supersede keeps the other keys of the request in flight",
    `Quick,
    () => {
      let value = supersede_value();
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
        resent: false,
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
  resent: false,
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
        resent: false,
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

/* a request reposted under its id (a resend of every piece) keeps its row
   and adds the repost's bytes */
let test_resend_bytes = () =>
  test_case(
    "a reposted request's bytes are added to its row",
    `Quick,
    () => {
      let request: WorkerServer.Request.t = {
        request_id: 99,
        batch: [("k", supersede_value())],
      };
      let encoded =
        WorkerServer.Active.encode_request(
          Evaluate(Web.WorkerClient.posted_of(~full=true, request)),
        );
      let size = WorkerServer.Active.size_request(encoded);
      Web.EvalMetrics.sync(~enabled=true);
      Web.EvalMetrics.history := [];
      Web.EvalMetrics.record_sent(~request, ~encoded);
      Web.EvalMetrics.record_sent(~request, ~encoded);
      let rows = Web.EvalMetrics.history^;
      Web.EvalMetrics.history := [];
      Web.EvalMetrics.sync(~enabled=false);
      check(int, "one row", 1, List.length(rows));
      check(
        bool,
        "both posts' bytes",
        true,
        Core.Byte_units.equal(
          List.hd_exn(rows).req_bytes,
          Core.Byte_units.Infix.(size + size),
        ),
      );
    },
  );

/* The cost gate: a request takes the incremental path when its program is
 * large or its previous evaluation was expensive. Uses id-preserving edits —
 * re-parsing would mint fresh ids and nothing could be reused regardless of
 * the gate. */
let request = (exp: Exp.t): (WorkerServer.key, WorkerServer.Evaluation.value) => {
  let (info_map, elab) = Test_Evaluator_Incremental.statics_and_elab(exp);
  (
    "cell",
    {
      expr: elab,
      eval_info_map:
        Test_Evaluator_Incremental.eval_info_of_statics(info_map),
      prev: UseResident,
      stream: Full,
    },
  );
};

/* The worker's reuse plan for a request, and the cache its evaluation
 * leaves, with [prev] as the worker's resident cache. */
let run = (~prev=IncrEval.empty, exp: Exp.t) => {
  let (key, value) as item = request(exp);
  WorkerServer.put_resident(key, prev);
  let (_, plan) = WorkerServer.predict_reuse_for_request(item);
  switch (
    Evaluator.evaluate(
      ~prev=WorkerServer.gated_prev(~key, value),
      ~eval_info=value.eval_info_map,
      ~env=Builtins.env_init,
      value.expr,
    )
  ) {
  | (_, state) => (plan, state.incr_eval)
  | exception _ => fail("evaluation failed")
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
    | BinOp(op, lhs, {term: Atom(Int(_)), _} as rhs) => {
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
        sprintf("cold run is over the cost threshold (%d steps)", cold_steps),
        true,
        cold_steps >= WorkerServer.incremental_min_prev_steps,
      );

      let exp2 = set_addend(2, exp1);
      let (_, req2) = request(exp2);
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

/* #2941: a scratchpad's worker key was its name, so renaming one while it
 * evaluated and then editing it sent the edit under a new key: supersede
 * carried the obsolete request along (its replies landing on the editor,
 * its runaway eval eating the new request's timeout). The key is the
 * slide's uid now, which a rename keeps; and a reply for a slide that is no
 * longer current is dropped. */
let test_rename_mid_evaluation = () =>
  test_case(
    "renaming a scratchpad mid-evaluation, then editing it, supersedes the old request",
    `Quick,
    () => {
      let sp = Web.ScratchMode.Scratchpad.blank_code("A");
      let key = Web.ScratchMode.Scratchpad.worker_key(sp);
      let log = ref([]);
      /* the evaluation in flight when the rename happens */
      let in_flight = latest_of(1, [key], logging_callbacks(log, "old"));
      let renamed = Web.ScratchMode.Scratchpad.rename("B", sp);
      check(
        string,
        "the rename keeps the worker key",
        key,
        Web.ScratchMode.Scratchpad.worker_key(renamed),
      );
      check(
        bool,
        "another slide's key differs",
        false,
        String.equal(
          key,
          Web.ScratchMode.Scratchpad.worker_key(
            Web.ScratchMode.Scratchpad.blank_code("A"),
          ),
        ),
      );
      /* the edit after the rename requests the renamed slide */
      let (batch, merged) =
        Web.WorkerClient.supersede(
          Some(in_flight),
          [
            (
              Web.ScratchMode.Scratchpad.worker_key(renamed),
              supersede_value(),
            ),
          ],
          logging_callbacks(log, "new"),
        );
      check(
        list(string),
        "nothing obsolete rides along",
        [key],
        List.map(batch, ~f=fst),
      );
      fire_all(merged, [key]);
      check(
        bool,
        "the old request's callbacks never fire",
        true,
        List.for_all(log^, ~f=((who, _, _)) => String.equal(who, "new")),
      );
      /* a reply lands on the slide that asked, not on whichever is current */
      let other = Web.ScratchMode.Scratchpad.blank_code("C");
      let model: Web.ScratchMode.Model.t = {
        current: 0,
        scratchpads: [renamed, other],
      };
      let reply = (uid, model) =>
        Web.ScratchMode.Update.update(
          ~schedule_action=_ => (),
          ~settings=Web.Globals.Model.init().settings,
          ~is_documentation=false,
          WorkerResult(
            uid,
            UpdateResult(ProgramResult.ResultFail(Timeout)),
          ),
          model,
        ).
          model;
      let result = (m: Web.ScratchMode.Model.t) =>
        switch (List.nth_exn(m.scratchpads, 0).kind) {
        | Code({editor, _}) => editor.result.result
        | Drv(_) => fail("a code slide")
        };
      check(
        bool,
        "another slide's reply is dropped",
        true,
        phys_equal(model, reply(other.uid, model)),
      );
      check(
        bool,
        "the current slide's reply is applied",
        false,
        phys_equal(result(model), result(reply(renamed.uid, model))),
      );
    },
  );

/* #2941: the worker's resident caches are bounded, least recently used out */
let resident_value = (steps: int): WorkerServer.Response.value =>
  Ok((
    parse("1"),
    {
      ...EvaluatorState.empty,
      incr_eval: {
        ...IncrEval.empty,
        steps,
      },
    },
  ));

let resident_steps = key =>
  WorkerServer.resolve_prev(~key, UseResident).steps;

let test_resident_lru = () =>
  test_case(
    "resident caches keep only the most recently used keys",
    `Quick,
    () => {
      Stdlib.Hashtbl.reset(WorkerServer.resident);
      let cap = WorkerServer.resident_capacity;
      let key = i => "k" ++ string_of_int(i);
      /* many distinct keys: a scratchpad per slide, over a long session */
      for (i in 0 to 3 * cap - 1) {
        WorkerServer.store_resident(key(i), resident_value(i + 1));
      };
      check(
        int,
        "bounded",
        cap,
        Stdlib.Hashtbl.length(WorkerServer.resident),
      );
      check(
        list(string),
        "the newest stay, newest first",
        List.init(cap, ~f=j => key(3 * cap - 1 - j)),
        WorkerServer.resident_keys(),
      );
      check(
        int,
        "an evicted key evaluates cold",
        0,
        resident_steps(key(0)),
      );
      /* reading a key makes it recent: the next store evicts another */
      let oldest = key(2 * cap);
      check(
        int,
        "the oldest is resident",
        2 * cap + 1,
        resident_steps(oldest),
      );
      WorkerServer.store_resident("fresh", resident_value(7));
      check(int, "the read one stays", 2 * cap + 1, resident_steps(oldest));
      check(
        int,
        "the least recently used went",
        0,
        resident_steps(key(2 * cap + 1)),
      );
      check(
        int,
        "still bounded",
        cap,
        Stdlib.Hashtbl.length(WorkerServer.resident),
      );
      /* a failed evaluation stores nothing */
      WorkerServer.store_resident("failed", Error(ProgramResult.Timeout));
      check(int, "no cache for a failure", 0, resident_steps("failed"));
      /* a deleted scratchpad's cache goes at once */
      WorkerServer.evict_resident(["fresh", oldest]);
      check(int, "evicted", 0, resident_steps("fresh"));
      check(
        int,
        "evicted keys free their slots",
        cap - 2,
        Stdlib.Hashtbl.length(WorkerServer.resident),
      );
      Stdlib.Hashtbl.reset(WorkerServer.resident);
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
      test_rename_mid_evaluation(),
    ],
  ),
  ("WorkerServer resident caches", [test_resident_lru()]),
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
      test_slim_entries(),
      test_resend_bytes(),
      test_isomorphic(~name="Marshal", (module WorkerServer.MarshalEncoding)),
      test_isomorphic(~name="Direct", (module WorkerServer.DirectEncoding)),
      test_isomorphic(~name="Sexp", (module WorkerServer.SexpEncoding)),
    ],
  ),
];
