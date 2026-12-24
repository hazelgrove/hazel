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

let rt_request_of_encoding =
    (encoding: (module WorkerServer.ENCODING))
    : (
        (~clone: bool, WorkerServer.ClientMessage.t) =>
        WorkerServer.ClientMessage.t
      ) => {
  module M = (val encoding);
  (~clone, msg) => {
    let w = M.encode_request(msg);
    let w = clone ? structured_clone(w) : w;
    M.decode_request(w);
  };
};

let request_of_exp = (e: Exp.t): WorkerServer.ClientMessage.t =>
  WorkerServer.ClientMessage.Evaluate({
    request_id: 1,
    batch: [
      (
        "cell",
        {
          expr: e,
          eval_info_map: EvalInfo.empty,
          prev: IncrEval.empty,
        },
      ),
    ],
  });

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

/* Unwrap the single-cell messages the fixtures build. The message variants are
 * matched exhaustively, so a new constructor has to be considered here rather
 * than slipping past a shape assertion. */
let batch_of_request = (msg: WorkerServer.ClientMessage.t) => {
  let WorkerServer.ClientMessage.Evaluate({ batch, _ }) = msg;
  batch;
};

let response_of_message =
    (msg: WorkerServer.ServerMessage.t): WorkerServer.Response.t =>
  switch (msg) {
  | WorkerServer.ServerMessage.Result({ response, _ }) => response
  | WorkerServer.ServerMessage.Ack(_)
  | WorkerServer.ServerMessage.ReusePlan(_)
  | WorkerServer.ServerMessage.Stream(_)
  | WorkerServer.ServerMessage.DecodeError(_)
  | WorkerServer.ServerMessage.Coverage(_) =>
    fail("expected a Result message")
  };

let request_cell = (msg: WorkerServer.ClientMessage.t) =>
  switch (batch_of_request(msg)) {
  | [("cell", value)] => value
  | _ => fail("expected exactly one \"cell\" request")
  };

let response_cell =
    (msg: WorkerServer.ServerMessage.t): (Exp.t, EvaluatorState.t) =>
  switch (response_of_message(msg)) {
  | [("cell", Ok(result))] => result
  | [("cell", Error(_))] => fail("\"cell\" evaluated to an error")
  | _ => fail("expected exactly one \"cell\" response")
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
      let (e', _) = response_cell(rt(~clone=true, response_of_exp(e)));
      check(bool, "decoded equals original", true, Exp.fast_equal(e, e'));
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
      | WorkerServer.ServerMessage.Ack(_)
      | WorkerServer.ServerMessage.ReusePlan(_)
      | WorkerServer.ServerMessage.Stream(_)
      | WorkerServer.ServerMessage.DecodeError(_)
      | WorkerServer.ServerMessage.Coverage(_) =>
        fail("round-trip did not preserve response shape")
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

/* jsoo canonicalizes NaN signs and payloads in both Int64 conversions. */
let check_float_bits = (label: string, expected: float, actual: float): unit =>
  if (Float.is_nan(expected)) {
    check(bool, label ++ " is_nan", true, Float.is_nan(actual));
  } else {
    check(
      string,
      label ++ " bits",
      Printf.sprintf("0x%016Lx", Int64.bits_of_float(expected)),
      Printf.sprintf("0x%016Lx", Int64.bits_of_float(actual)),
    );
  };

let extract_float_exp = (e: Exp.t): float =>
  switch (e.term) {
  | Atom(Float(f)) => f
  | _ => fail("expected Atom(Float(_))")
  };

let extract_parens_exp = (e: Exp.t): Exp.t =>
  switch (e.term) {
  | Parens(inner) => inner
  | _ => fail("expected Parens")
  };

let extract_tuple_exps = (e: Exp.t): list(Exp.t) =>
  switch (e.term) {
  | Tuple(es) => es
  | _ => fail("expected Tuple")
  };

let extract_float_tuple = (e: Exp.t): list(float) =>
  List.map(extract_tuple_exps(e), ~f=extract_float_exp);

/* Exercise both directions through structuredClone. */
let test_marshal_float_round_trip = (): test_case(_) =>
  test_case(
    "Marshal: preserve non-NaN bits and NaN-ness in both directions",
    `Quick,
    () => {
      let rt_req = rt_request_of_encoding((module WorkerServer.Active));
      let rt_resp = rt_of_encoding((module WorkerServer.Active));
      let float_cases: list((string, float)) = [
        ("-0.0", (-0.0)),
        ("0.0", 0.0),
        ("nan", Float.nan),
        ("-nan", Float.neg(Float.nan)),
        ("0.0 /. 0.0", 0.0 /. 0.0),
        ("infinity", Float.infinity),
        ("-infinity", Float.neg_infinity),
        ("1e-310 (subnormal)", 1e-310),
        ("-1e-310 (neg subnormal)", (-1e-310)),
        ("min subnormal", Float.min_positive_subnormal_value),
        ("min normal", Float.min_positive_normal_value),
        ("max finite", Float.max_finite_value),
        ("1.0", 1.0),
        ("-1.0", (-1.0)),
        ("42.0", 42.0),
        ("-2^31", (-2147483648.0)),
        ("2^31", 2147483648.0),
        ("pi", Float.pi),
      ];
      List.iter(
        float_cases,
        ~f=((name, f)) => {
          let e = Exp.fresh(Atom(Float(f)));
          /* Request direction */
          let req_msg = request_of_exp(e);
          let { expr: e', _ }: WorkerServer.Request.value =
            request_cell(rt_req(~clone=true, req_msg));
          check_float_bits("req " ++ name, f, extract_float_exp(e'));
          /* Caller's input must remain unmutated after encode */
          check_float_bits(
            "input unmutated after req " ++ name,
            f,
            extract_float_exp(e),
          );
          /* Response direction */
          let resp_msg = response_of_exp(e);
          let (e', _) = response_cell(rt_resp(~clone=true, resp_msg));
          check_float_bits("resp " ++ name, f, extract_float_exp(e'));
          check_float_bits(
            "input unmutated after resp " ++ name,
            f,
            extract_float_exp(e),
          );
        },
      );
      /* Coexistence of -0.0, +0.0, multiple -0.0s, and special values in one
       * message (ensures Marshal sharing does not conflate -0.0 with +0.0). */
      let mixed = [
        (-0.0),
        0.0,
        (-0.0),
        1e-310,
        Float.infinity,
        Float.neg_infinity,
        Float.nan,
      ];
      let tuple_exp =
        Exp.fresh(
          Tuple(List.map(mixed, ~f=f => Exp.fresh(Atom(Float(f))))),
        );
      let { expr: e', _ }: WorkerServer.Request.value =
        request_cell(rt_req(~clone=true, request_of_exp(tuple_exp)));
      List.iter2_exn(mixed, extract_float_tuple(e'), ~f=(a, b) =>
        check_float_bits("req mixed", a, b)
      );
      let (e', _) =
        response_cell(rt_resp(~clone=true, response_of_exp(tuple_exp)));
      List.iter2_exn(mixed, extract_float_tuple(e'), ~f=(a, b) =>
        check_float_bits("resp mixed", a, b)
      );
      /* Explicitly verify display formatting of -0.0 vs 0.0 after round-trip. */
      let (e', _) =
        response_cell(
          rt_resp(
            ~clone=true,
            response_of_exp(Exp.fresh(Atom(Float(-0.0)))),
          ),
        );
      check(
        string,
        "-0.0 formats with minus sign",
        "-0.0",
        Atom.to_literal(Float(extract_float_exp(e'))),
      );
    },
  );

let test_marshal_traversal_rollback = (): test_case(_) =>
  test_case(
    "Marshal: restore earlier -0.0 fields when traversal raises",
    `Quick,
    () => {
      module Js = Js_of_ocaml.Js;
      /* A tuple whose third field raises on the first read, before Marshal
       * can run. Use a regular block so jsoo 6 also walks its fields. */
      let input: (float, float, unit) =
        Js.Unsafe.fun_call(
          Js.Unsafe.pure_js_expr(
            {|(function (raise) {
                 var block = [0, -0, -0];
                 Object.defineProperty(block, 3, {get: raise});
                 return block;
               })|},
          ),
          [|
            Js.Unsafe.inject(Js.wrap_callback(() => failwith("traversal"))),
          |],
        );
      switch (WorkerServer.MarshalNegZero.to_string(input)) {
      | exception (Failure(msg)) =>
        check(string, "getter raised", "traversal", msg)
      /* `to_string` returns a `string` (not a variant); any returned payload
       * means the expected traversal exception was absent. */
      | _ => fail("expected the traversal to raise")
      };
      let (first, second, _) = input;
      check_float_bits("first field restored", -0.0, first);
      check_float_bits("second field restored", -0.0, second);
    },
  );

type all_float_record = {
  neg_zero: float,
  pos_zero: float,
  subnormal: float,
};

/* Exercises MarshalNegZero edge cases not covered by flat expression lists:
 * 1. Exception rollback: when Marshal raises (e.g. on a closure), the `finally`
 *    loop must restore every patched `-0.0` slot in the caller's graph.
 * 2. Shared DAG node: referencing the same `Exp.t` carrying `-0.0` twice in a
 *    `Tuple` must round-trip both slots as `-0.0` without confusing the visited
 *    set on encode or decode.
 * 3. `Double_array_tag` (tag 254): both `float array` and all-float records
 *    must round-trip `-0.0` and `+0.0` bit-identically without mutating inputs
 *    (also guards against jsoo 6's `CODE_DOUBLE_ARRAY` coercion hazard). */
let test_marshal_neg_zero_edge_cases = (): test_case(_) =>
  test_case(
    "Marshal: -0.0 exception rollback, shared DAG, and Double_array_tag",
    `Quick,
    () => {
      let rt_req = rt_request_of_encoding((module WorkerServer.Active));
      let rt_resp = rt_of_encoding((module WorkerServer.Active));
      let rt_val: 'a. 'a => 'a = x =>
        WorkerServer.MarshalNegZero.from_string(
          structured_clone(WorkerServer.MarshalNegZero.to_string(x)),
        );

      /* 1. Exception-path rollback when Marshal raises on a closure. */
      let neg_zero_exp = Exp.fresh(Atom(Float(-0.0)));
      let neg_zero_arr = [|(-0.0), 0.0, (-0.0)|];
      let unmarshalable = (neg_zero_exp, neg_zero_arr, () => ());
      switch (WorkerServer.MarshalNegZero.to_string(unmarshalable)) {
      | exception (Invalid_argument(_) | Failure(_)) => ()
      | exception exn =>
        fail(
          "expected Invalid_argument or Failure on closure, got "
          ++ Exn.to_string(exn),
        )
      /* `to_string` returns a `string` (not a variant); any returned payload
       * means the expected exception was absent. */
      | _ => fail("expected MarshalNegZero.to_string to raise on closure")
      };
      check_float_bits(
        "exp -0.0 restored after Marshal exn",
        -0.0,
        extract_float_exp(neg_zero_exp),
      );
      check_float_bits(
        "float array[0] -0.0 restored after Marshal exn",
        -0.0,
        neg_zero_arr[0],
      );
      check_float_bits(
        "float array[1] 0.0 intact after Marshal exn",
        0.0,
        neg_zero_arr[1],
      );
      check_float_bits(
        "float array[2] -0.0 restored after Marshal exn",
        -0.0,
        neg_zero_arr[2],
      );

      /* 2. Shared DAG node containing -0.0 referenced twice in a Tuple. */
      let shared_neg_zero = Exp.fresh(Atom(Float(-0.0)));
      let dag_exp = Exp.fresh(Tuple([shared_neg_zero, shared_neg_zero]));
      let check_dag = (label: string, decoded: Exp.t) =>
        switch (extract_tuple_exps(decoded)) {
        | [e1, e2] =>
          check_float_bits(label ++ " elem 1", -0.0, extract_float_exp(e1));
          check_float_bits(label ++ " elem 2", -0.0, extract_float_exp(e2));
          check(
            bool,
            label ++ " preserves sharing",
            true,
            phys_equal(e1, e2),
          );
        | _ => fail(label ++ ": expected 2-element Tuple")
        };
      let { expr: e', _ }: WorkerServer.Request.value =
        request_cell(rt_req(~clone=true, request_of_exp(dag_exp)));
      check_dag("req DAG", e');
      check_float_bits(
        "shared input unmutated after req",
        -0.0,
        extract_float_exp(shared_neg_zero),
      );
      let (e', _) =
        response_cell(rt_resp(~clone=true, response_of_exp(dag_exp)));
      check_dag("resp DAG", e');
      check_float_bits(
        "shared input unmutated after resp",
        -0.0,
        extract_float_exp(shared_neg_zero),
      );

      /* 3. Double_array_tag (254): float array and all-float record. */
      let farr = [|
        (-0.0),
        0.0,
        (-0.0),
        1e-310,
        Float.infinity,
        Float.neg_infinity,
        Float.nan,
      |];
      check(
        int,
        "float array has Double_array_tag (254)",
        Stdlib.Obj.double_array_tag,
        Stdlib.Obj.tag(Stdlib.Obj.repr(farr)),
      );
      let original_bits = Array.map(farr, ~f=Int64.bits_of_float);
      let check_array = (label, values) => {
        check(
          int,
          label ++ " length",
          Array.length(original_bits),
          Array.length(values),
        );
        Array.iteri(original_bits, ~f=(i, bits) =>
          check_float_bits(
            Printf.sprintf("%s[%d]", label, i),
            Int64.float_of_bits(bits),
            values[i],
          )
        );
      };
      let farr' = rt_val(farr);
      check_array("decoded float array", farr');
      check_array("original float array", farr);

      let frec: all_float_record = {
        neg_zero: (-0.0),
        pos_zero: 0.0,
        subnormal: (-1e-310),
      };
      check(
        int,
        "all-float record has Double_array_tag (254)",
        Stdlib.Obj.double_array_tag,
        Stdlib.Obj.tag(Stdlib.Obj.repr(frec)),
      );
      let frec': all_float_record = rt_val(frec);
      check_float_bits("all-float record.neg_zero", -0.0, frec'.neg_zero);
      check_float_bits("all-float record.pos_zero", 0.0, frec'.pos_zero);
      check_float_bits(
        "all-float record.subnormal",
        -1e-310,
        frec'.subnormal,
      );
      check_float_bits(
        "all-float record input unmutated",
        -0.0,
        frec.neg_zero,
      );

      /* Mixed scalar -0.0 + float array -0.0 in one payload, top-level -0.0,
       * and fast-path (no prefix byte) when no -0.0 is present. */
      let (scalar', arr'): (float, array(float)) =
        rt_val(((-0.0), [|(-0.0), 0.0|]));
      check_float_bits("mixed scalar -0.0", -0.0, scalar');
      check_float_bits("mixed float array[0]", -0.0, arr'[0]);
      check_float_bits("mixed float array[1]", 0.0, arr'[1]);
      check_float_bits("top-level -0.0", -0.0, rt_val(-0.0));
      let no_neg_zero_wire =
        WorkerServer.MarshalNegZero.to_string([|0.0, 1.5|]);
      check(
        bool,
        "no -0.0 omits prefix byte",
        false,
        Char.equal(
          no_neg_zero_wire.[0],
          WorkerServer.MarshalNegZero.neg_zero_prefix,
        ),
      );
    },
  );

/* Floats inside EvaluatorState (probe Sample.value and Sample.time) and in a
 * typical program also survive the active worker encoding. */
let test_marshal_float_in_state_and_program = (): test_case(_) =>
  test_case(
    "Marshal: floats in EvaluatorState samples and a typical program",
    `Quick,
    () => {
      let rt_req = rt_request_of_encoding((module WorkerServer.Active));
      let rt_resp = rt_of_encoding((module WorkerServer.Active));
      /* Typical program round-trip in both directions */
      let prog = parse("let x = 1.5 +. -0.0 in (x, 0.0, -0.0)");
      let { expr: prog', _ }: WorkerServer.Request.value =
        request_cell(rt_req(~clone=true, request_of_exp(prog)));
      check(
        bool,
        "req program preserved",
        true,
        Exp.fast_equal(prog, prog'),
      );
      let (prog', _) =
        response_cell(rt_resp(~clone=true, response_of_exp(prog)));
      check(
        bool,
        "resp program preserved",
        true,
        Exp.fast_equal(prog, prog'),
      );
      /* Sample.t carries both a float `time` field and a DHExp `value`. */
      let sid = Id.mk();
      let sample: Sample.t = {
        id: 1,
        syntax_id: sid,
        value: Exp.fresh(Atom(Float(-0.0))),
        env: [],
        call_stack: [],
        args: None,
        frame: None,
        time: (-0.0),
        seq: 0,
        origin: Probe,
        step_start: 0,
        step_end: 1,
      };
      let state: EvaluatorState.t = {
        ...EvaluatorState.empty,
        probes: Sample.Map.extend(sid, sample, Sample.Map.empty),
      };
      let resp =
        WorkerServer.ServerMessage.Result({
          request_id: 1,
          response: [
            ("cell", Ok((Exp.fresh(Atom(Float(1e-310))), state))),
          ],
          eval_time,
        });
      let (e', state') = response_cell(rt_resp(~clone=true, resp));
      check_float_bits("result 1e-310", 1e-310, extract_float_exp(e'));
      switch (Sample.Map.lookup(sid, state'.probes)) {
      | Some([s']) =>
        check_float_bits("sample.time -0.0", -0.0, s'.time);
        check_float_bits(
          "sample.value -0.0",
          -0.0,
          extract_float_exp(s'.value),
        );
      | _ => fail("expected one probe sample")
      };
    },
  );

/* The -0.0 encode/decode walks must remain iterative (depth-proof at 20k). */
let test_marshal_deep_neg_zero = (): test_case(_) =>
  test_case(
    "Marshal: deep (20k) wrapping -0.0 through structuredClone",
    `Quick,
    () => {
      let e = ref(Exp.fresh(Atom(Float(-0.0))));
      for (_ in 1 to 20000) {
        e := Exp.fresh(Parens(e^));
      };
      let rt_resp = rt_of_encoding((module WorkerServer.Active));
      let (e', _) =
        response_cell(rt_resp(~clone=true, response_of_exp(e^)));
      let cur = ref(e');
      for (_ in 1 to 20000) {
        cur := extract_parens_exp(cur^);
      };
      check_float_bits("leaf -0.0", -0.0, extract_float_exp(cur^));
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

/* Fake timers and Worker constructor for testing WorkerClient under Node. */
type fake_worker = {
  js:
    Js_of_ocaml.Js.t(
      Js_of_ocaml.Worker.worker(
        WorkerServer.Active.request,
        WorkerServer.Active.response,
      ),
    ),
  terminated: ref(bool),
  posted: ref(list(WorkerServer.Active.request)),
};

type fake_timer = {
  id: int,
  delay_ms: float,
  callback: unit => unit,
};

type fake_browser = {
  workers: ref(list(fake_worker)),
  timers: ref(list(fake_timer)),
  cleared_timers: ref(list(int)),
};

let make_fake_worker = (): fake_worker => {
  module Js = Js_of_ocaml.Js;
  let terminated = ref(false);
  let posted = ref([]);
  let js =
    Js.Unsafe.obj([|
      (
        "terminate",
        Js.Unsafe.inject(Js.wrap_callback(() => terminated := true)),
      ),
      (
        "postMessage",
        Js.Unsafe.inject(Js.wrap_callback(msg => posted := posted^ @ [msg])),
      ),
    |]);
  {
    js,
    terminated,
    posted,
  };
};

let dispatch_worker_event = (worker, handler, evt) => {
  module Js = Js_of_ocaml.Js;
  ignore(Js.Unsafe.meth_call(worker, handler, [|Js.Unsafe.inject(evt)|]));
};

let deliver_worker_data = (worker, data) => {
  module Js = Js_of_ocaml.Js;
  let evt = Js.Unsafe.obj([|("data", Js.Unsafe.inject(data))|]);
  dispatch_worker_event(worker, "onmessage", evt);
};

let with_fake_browser = (~on_create=?, f: fake_browser => unit): unit => {
  module Client = Web.WorkerClient;
  module Js = Js_of_ocaml.Js;
  let g = Js.Unsafe.global;
  let orig_set_timeout = Js.Unsafe.get(g, "setTimeout");
  let orig_clear_timeout = Js.Unsafe.get(g, "clearTimeout");
  let orig_create_worker = Client.create_worker^;
  let next_timer_id = ref(0);
  let env = {
    workers: ref([]),
    timers: ref([]),
    cleared_timers: ref([]),
  };
  let set_timeout =
    Js.wrap_callback((cb, delay) => {
      incr(next_timer_id);
      let id = next_timer_id^;
      let callback = () => ignore(Js.Unsafe.fun_call(cb, [||]));
      env.timers :=
        env.timers^
        @ [
          {
            id,
            delay_ms: Js.float_of_number(delay),
            callback,
          },
        ];
      id;
    });
  let clear_timeout =
    Js.wrap_callback(id => {
      env.cleared_timers := env.cleared_timers^ @ [id];
      env.timers := List.filter(env.timers^, ~f=t => t.id != id);
    });
  Js.Unsafe.set(g, "setTimeout", set_timeout);
  Js.Unsafe.set(g, "clearTimeout", clear_timeout);
  Client.cancel();
  Client.worker_ref := None;
  Client.create_worker :=
    (
      name => {
        switch (on_create) {
        | Some(hook) => hook(name)
        | None => ()
        };
        let w = make_fake_worker();
        env.workers := env.workers^ @ [w];
        w.js;
      }
    );
  Exn.protect(
    ~f=() => f(env),
    ~finally=
      () => {
        Client.cancel();
        Client.worker_ref := None;
        Client.create_worker := orig_create_worker;
        Js.Unsafe.set(g, "setTimeout", orig_set_timeout);
        Js.Unsafe.set(g, "clearTimeout", orig_clear_timeout);
      },
  );
};

let test_restarts_counted_on_replacement_creation = () =>
  test_case(
    "EvalMetrics.restarts increments only when a replacement worker is created",
    `Quick,
    () => {
      module Client = Web.WorkerClient;
      let should_fail = ref(false);
      Exn.protect(
        ~finally=() => Web.EvalMetrics.sync(~enabled=false),
        ~f=
          () => {
            Web.EvalMetrics.sync(~enabled=true);
            with_fake_browser(
              ~on_create=
                _ =>
                  if (should_fail^) {
                    failwith("worker creation failed");
                  },
              env => {
                /* Ensure a live worker exists before snapshotting restarts. */
                ignore(Client.get_worker());
                let base = Web.EvalMetrics.restarts^;
                let w1 = List.hd_exn(env.workers^);
                deliver_worker_data(w1.js, "truncated");
                check(
                  int,
                  "retiring without creating a replacement does not count a restart",
                  base,
                  Web.EvalMetrics.restarts^,
                );
                should_fail := true;
                switch (Client.get_worker()) {
                | exception (Failure(_)) => ()
                | _ =>
                  /* JS worker object (not a variant): any return means the
                   * expected creation failure did not happen. */
                  fail("expected worker creation to fail")
                };
                check(
                  int,
                  "failed replacement creation does not count a restart",
                  base,
                  Web.EvalMetrics.restarts^,
                );
                should_fail := false;
                ignore(Client.get_worker());
                check(
                  int,
                  "successful replacement creation increments restarts once",
                  base + 1,
                  Web.EvalMetrics.restarts^,
                );
                ignore(Client.get_worker());
                check(
                  int,
                  "reusing live worker does not increment restarts",
                  base + 1,
                  Web.EvalMetrics.restarts^,
                );
              },
            );
          },
      );
    },
  );

let test_request_uses_cold_deadline_when_creating_worker = () =>
  test_case(
    "request uses cold-start Ack deadline when creating a replacement worker",
    `Quick,
    () => {
      module Client = Web.WorkerClient;
      with_fake_browser(env => {
        let ack_delay = () => {
          let timer =
            List.find_exn(env.timers^, ~f=t =>
              Float.(t.delay_ms < float_of_int(Client.eval_timeout_ms))
            );
          timer.delay_ms;
        };
        let send = () =>
          Client.request(
            [("a", supersede_value())],
            ~on_result=_ => (),
            ~on_timeout=_ => fail("unexpected timeout"),
            ~on_ack=_ => (),
            ~on_stream=(_, _) => (),
          );
        /* Warm worker uses the 5 s Ack deadline. */
        ignore(Client.get_worker());
        send();
        check(
          bool,
          "warm worker uses 5 s Ack deadline",
          true,
          Float.equal(ack_delay(), 5000.),
        );
        /* Retire the worker via a malformed response; the next request
         * creates a replacement and must arm the 15 s cold-start deadline. */
        let w1 = List.hd_exn(env.workers^);
        deliver_worker_data(w1.js, "truncated");
        check(
          bool,
          "worker retired",
          true,
          Option.is_none(Client.worker_ref^),
        );
        send();
        check(
          bool,
          "replacement worker uses 15 s cold-start Ack deadline",
          true,
          Float.equal(ack_delay(), 15000.),
        );
        /* Subsequent request on the now-warm worker uses 5 s again. */
        let w2 = List.nth_exn(env.workers^, 1);
        let req_id =
          switch (Client.latest_request^) {
          | Some(latest) => latest.request.request_id
          | None => fail("expected in-flight request")
          };
        deliver_worker_data(
          w2.js,
          WorkerServer.Active.encode_response(
            WorkerServer.ServerMessage.Result({
              request_id: req_id,
              response: [("a", Ok((parse("1"), EvaluatorState.empty)))],
              eval_time,
            }),
          ),
        );
        send();
        check(
          bool,
          "subsequent warm request returns to 5 s Ack deadline",
          true,
          Float.equal(ack_delay(), 5000.),
        );
      });
    },
  );

let test_worker_onerror_retries_before_failing = () =>
  test_case(
    "Worker onerror before Ack retries before failing cells",
    `Quick,
    () => {
      module Client = Web.WorkerClient;
      module Js = Js_of_ocaml.Js;
      /* 1. Transient load failure: onerror before Ack retries and succeeds. */
      with_fake_browser(env => {
        let replies = ref([]);
        Client.request(
          [("a", supersede_value())],
          ~on_result=r => replies := replies^ @ r,
          ~on_timeout=_ => fail("unexpected timeout"),
          ~on_ack=_ => (),
          ~on_stream=(_, _) => (),
        );
        let w1 = List.hd_exn(env.workers^);
        let req_id =
          switch (Client.latest_request^) {
          | Some(latest) => latest.request.request_id
          | None => fail("expected in-flight request")
          };
        dispatch_worker_event(w1.js, "onerror", Js.Unsafe.obj([||]));
        check(bool, "first worker terminated", true, w1.terminated^);
        check(
          bool,
          "worker_ref cleared",
          true,
          Option.is_none(Client.worker_ref^),
        );
        check(
          int,
          "cells did not fail on first error",
          0,
          List.length(replies^),
        );
        switch (Client.latest_request^) {
        | Some(latest) =>
          check(int, "ack_retries incremented", 1, latest.ack_retries)
        | None => fail("request was dropped instead of retrying")
        };
        /* Fire the scheduled retry timer (the shorter non-20s timer). */
        let retry_timer =
          List.find_exn(env.timers^, ~f=t =>
            Float.(t.delay_ms < float_of_int(Client.eval_timeout_ms))
          );
        retry_timer.callback();
        check(
          int,
          "replacement worker created",
          2,
          List.length(env.workers^),
        );
        let w2 = List.nth_exn(env.workers^, 1);
        check(
          int,
          "request re-posted to replacement",
          1,
          List.length(w2.posted^),
        );
        check(
          bool,
          "cold-start ack deadline armed on retry",
          true,
          List.exists(env.timers^, ~f=t => Float.equal(t.delay_ms, 15000.)),
        );
        deliver_worker_data(
          w2.js,
          WorkerServer.Active.encode_response(
            WorkerServer.ServerMessage.Ack({ request_id: req_id }),
          ),
        );
        deliver_worker_data(
          w2.js,
          WorkerServer.Active.encode_response(
            WorkerServer.ServerMessage.Result({
              request_id: req_id,
              response: [("a", Ok((parse("1"), EvaluatorState.empty)))],
              eval_time,
            }),
          ),
        );
        switch (replies^) {
        | [("a", Ok(_))] => ()
        | [("a", Error(ProgramResult.Timeout))] =>
          fail("expected Ok after retry, got Timeout")
        | [("a", Error(ProgramResult.EvaulatorError(err)))] =>
          fail(
            "expected Ok after retry, got EvaluatorError: "
            ++ EvaluatorError.show(err),
          )
        | [("a", Error(ProgramResult.UnknownException(msg)))] =>
          fail("expected Ok after retry, got UnknownException: " ++ msg)
        | []
        | [_, _, ..._]
        | [(_, _)] => fail("expected a single reply for cell a")
        };
      });
      /* 2. Persistent error exhausts retries and fails cells. */
      with_fake_browser(env => {
        let replies = ref([]);
        Client.request(
          [("a", supersede_value())],
          ~on_result=r => replies := replies^ @ r,
          ~on_timeout=_ => fail("unexpected timeout"),
          ~on_ack=_ => (),
          ~on_stream=(_, _) => (),
        );
        for (attempt in 1 to 3) {
          let w = List.last_exn(env.workers^);
          dispatch_worker_event(w.js, "onerror", Js.Unsafe.obj([||]));
          check(
            int,
            Printf.sprintf("attempt %d does not fail cells yet", attempt),
            0,
            List.length(replies^),
          );
          let retry_timer =
            List.find_exn(env.timers^, ~f=t =>
              Float.(t.delay_ms < float_of_int(Client.eval_timeout_ms))
            );
          retry_timer.callback();
        };
        let final_worker = List.last_exn(env.workers^);
        dispatch_worker_event(
          final_worker.js,
          "onerror",
          Js.Unsafe.obj([||]),
        );
        switch (replies^) {
        | [("a", Error(ProgramResult.UnknownException(msg)))] =>
          check(
            bool,
            "exhausted retries report worker failure",
            true,
            String.is_substring(msg, ~substring="Evaluation worker failed"),
          )
        | [("a", Ok(_))] =>
          fail("expected worker failure after exhausting retries, got Ok")
        | [("a", Error(ProgramResult.Timeout))] =>
          fail(
            "expected worker failure after exhausting retries, got Timeout",
          )
        | [("a", Error(ProgramResult.EvaulatorError(err)))] =>
          fail(
            "expected worker failure after exhausting retries, got EvaluatorError: "
            ++ EvaluatorError.show(err),
          )
        | []
        | [_, _, ..._]
        | [(_, _)] => fail("expected a single reply for cell a")
        };
      });
      /* 3. An error after Ack fails immediately without retrying. */
      with_fake_browser(env => {
        let replies = ref([]);
        Client.request(
          [("a", supersede_value())],
          ~on_result=r => replies := replies^ @ r,
          ~on_timeout=_ => fail("unexpected timeout"),
          ~on_ack=_ => (),
          ~on_stream=(_, _) => (),
        );
        let w = List.hd_exn(env.workers^);
        let req_id =
          switch (Client.latest_request^) {
          | Some(latest) => latest.request.request_id
          | None => fail("expected in-flight request")
          };
        deliver_worker_data(
          w.js,
          WorkerServer.Active.encode_response(
            WorkerServer.ServerMessage.Ack({ request_id: req_id }),
          ),
        );
        dispatch_worker_event(w.js, "onerror", Js.Unsafe.obj([||]));
        switch (replies^) {
        | [("a", Error(ProgramResult.UnknownException(msg)))] =>
          check(
            bool,
            "post-Ack error fails immediately",
            true,
            String.is_substring(msg, ~substring="Evaluation worker failed"),
          )
        | [("a", Ok(_))] =>
          fail("expected immediate worker failure after Ack, got Ok")
        | [("a", Error(ProgramResult.Timeout))] =>
          fail("expected immediate worker failure after Ack, got Timeout")
        | [("a", Error(ProgramResult.EvaulatorError(err)))] =>
          fail(
            "expected immediate worker failure after Ack, got EvaluatorError: "
            ++ EvaluatorError.show(err),
          )
        | []
        | [_, _, ..._]
        | [(_, _)] => fail("expected a single reply for cell a")
        };
      });
    },
  );

let test_retired_worker_errors_ignored = () =>
  test_case(
    "Late errors from a retired worker do not fail its successor",
    `Quick,
    () => {
      module Client = Web.WorkerClient;
      module Js = Js_of_ocaml.Js;
      Exn.protect(
        ~finally=() => Web.EvalMetrics.sync(~enabled=false),
        ~f=
          () => {
            Web.EvalMetrics.sync(~enabled=true);
            with_fake_browser(env => {
              let replies = ref([]);
              ignore(Client.get_worker());
              let w1 = List.hd_exn(env.workers^);
              /* Retire w1, then start a request on its successor w2. */
              deliver_worker_data(w1.js, "truncated");
              Client.request(
                [("a", supersede_value())],
                ~on_result=r => replies := replies^ @ r,
                ~on_timeout=_ => fail("unexpected timeout"),
                ~on_ack=_ => (),
                ~on_stream=(_, _) => (),
              );
              let w2 = List.nth_exn(env.workers^, 1);
              let req_id =
                switch (Client.latest_request^) {
                | Some(latest) => latest.request.request_id
                | None => fail("expected in-flight request")
                };
              let timers_before = List.length(env.timers^);
              /* Fire every failure kind on the already-retired w1. */
              dispatch_worker_event(w1.js, "onerror", Js.Unsafe.obj([||]));
              deliver_worker_data(w1.js, "truncated");
              deliver_worker_data(
                w1.js,
                WorkerServer.Active.encode_response(
                  WorkerServer.ServerMessage.DecodeError("late decode error"),
                ),
              );
              check(bool, "successor not terminated", false, w2.terminated^);
              check(
                bool,
                "successor still installed",
                true,
                Option.exists(Client.worker_ref^, ~f=phys_equal(w2.js)),
              );
              check(
                int,
                "no failure delivered to cells",
                0,
                List.length(replies^),
              );
              check(
                int,
                "successor deadlines still armed",
                timers_before,
                List.length(env.timers^),
              );
              switch (Client.latest_request^) {
              | Some(latest) =>
                check(
                  int,
                  "in-flight request unchanged",
                  req_id,
                  latest.request.request_id,
                )
              | None =>
                fail("in-flight request was cleared by retired worker")
              };
              let metrics_row =
                List.find_exn(
                  Web.EvalMetrics.history^, ~f=(r: Web.EvalMetrics.record) =>
                  r.id == req_id
                );
              switch (metrics_row.status) {
              | Pending => ()
              | Success => fail("expected Pending status, got Success")
              | Failure => fail("expected Pending status, got Failure")
              | Timeout => fail("expected Pending status, got Timeout")
              };
              /* Successor can still complete the evaluation normally. */
              deliver_worker_data(
                w2.js,
                WorkerServer.Active.encode_response(
                  WorkerServer.ServerMessage.Result({
                    request_id: req_id,
                    response: [
                      ("a", Ok((parse("1"), EvaluatorState.empty))),
                    ],
                    eval_time,
                  }),
                ),
              );
              switch (replies^) {
              | [("a", Ok(_))] => ()
              | [("a", Error(ProgramResult.Timeout))] =>
                fail("expected Ok from successor, got Timeout")
              | [("a", Error(ProgramResult.EvaulatorError(err)))] =>
                fail(
                  "expected Ok from successor, got EvaluatorError: "
                  ++ EvaluatorError.show(err),
                )
              | [("a", Error(ProgramResult.UnknownException(msg)))] =>
                fail(
                  "expected Ok from successor, got UnknownException: " ++ msg,
                )
              | []
              | [_, _, ..._]
              | [(_, _)] => fail("expected a single reply for cell a")
              };
            });
          },
      );
    },
  );

let test_retired_worker_ack_does_not_cancel_retry = () =>
  test_case(
    "Late Ack from a retired worker does not cancel retry or successor Ack deadline",
    `Quick,
    () => {
      module Client = Web.WorkerClient;
      module Js = Js_of_ocaml.Js;
      with_fake_browser(env => {
        let replies = ref([]);
        Client.request(
          [("a", supersede_value())],
          ~on_result=r => replies := replies^ @ r,
          ~on_timeout=_ => fail("unexpected timeout"),
          ~on_ack=_ => (),
          ~on_stream=(_, _) => (),
        );
        let w1 = List.hd_exn(env.workers^);
        let req_id =
          switch (Client.latest_request^) {
          | Some(latest) => latest.request.request_id
          | None => fail("expected in-flight request")
          };
        /* Pre-Ack onerror retires w1 and schedules a backoff retry in ack_timeout_id. */
        dispatch_worker_event(w1.js, "onerror", Js.Unsafe.obj([||]));
        /* A queued Ack from retired w1 must not cancel the scheduled retry timer. */
        deliver_worker_data(
          w1.js,
          WorkerServer.Active.encode_response(
            WorkerServer.ServerMessage.Ack({ request_id: req_id }),
          ),
        );
        let retry_timer =
          switch (
            List.find(env.timers^, ~f=t =>
              Float.(t.delay_ms < float_of_int(Client.eval_timeout_ms))
            )
          ) {
          | Some(t) => t
          | None => fail("late Ack from retired worker cancelled retry timer")
          };
        retry_timer.callback();
        let w2 = List.nth_exn(env.workers^, 1);
        /* A late Ack from retired w1 must not clear w2's cold-start Ack deadline. */
        deliver_worker_data(
          w1.js,
          WorkerServer.Active.encode_response(
            WorkerServer.ServerMessage.Ack({ request_id: req_id }),
          ),
        );
        check(
          bool,
          "successor cold-start Ack deadline still armed",
          true,
          List.exists(env.timers^, ~f=t => Float.equal(t.delay_ms, 15000.)),
        );
        deliver_worker_data(
          w2.js,
          WorkerServer.Active.encode_response(
            WorkerServer.ServerMessage.Result({
              request_id: req_id,
              response: [("a", Ok((parse("1"), EvaluatorState.empty)))],
              eval_time,
            }),
          ),
        );
        switch (replies^) {
        | [("a", Ok(_))] => ()
        | [("a", Error(ProgramResult.Timeout))] =>
          fail("expected Ok after retry, got Timeout")
        | [("a", Error(ProgramResult.EvaulatorError(err)))] =>
          fail(
            "expected Ok after retry, got EvaluatorError: "
            ++ EvaluatorError.show(err),
          )
        | [("a", Error(ProgramResult.UnknownException(msg)))] =>
          fail("expected Ok after retry, got UnknownException: " ++ msg)
        | []
        | [_, _, ..._]
        | [(_, _)] => fail("expected a single reply for cell a")
        };
      });
    },
  );

let test_worker_decode_failures = () =>
  test_case(
    "Worker decode failures reach every waiting cell without a timeout",
    `Quick,
    () => {
      module Client = Web.WorkerClient;
      module Js = Js_of_ocaml.Js;
      /* Simulate the browser event boundary, including malformed wire data
       * that cannot be produced by the typed encoders. */
      let event = data =>
        Js.Unsafe.obj([|("data", Js.Unsafe.inject(data))|]);
      let check_failure = (~ack_first=false, expected, send) =>
        Exn.protect(
          ~finally=() => Web.EvalMetrics.sync(~enabled=false),
          ~f=
            () => {
              Web.EvalMetrics.sync(~enabled=true);
              with_fake_browser(env => {
                let replies = ref([]);
                let keys = ["a", "b"];
                Client.request(
                  List.map(keys, ~f=k => (k, supersede_value())),
                  ~on_result=results => replies := replies^ @ results,
                  ~on_timeout=_ => fail("unexpected timeout"),
                  ~on_ack=_ => fail("unexpected reuse plan"),
                  ~on_stream=(_, _) => fail("unexpected stream"),
                );
                let worker = List.hd_exn(env.workers^);
                let req_id =
                  switch (Client.latest_request^) {
                  | Some(latest) => latest.request.request_id
                  | None => fail("expected in-flight request")
                  };
                let before_row =
                  List.find_exn(
                    Web.EvalMetrics.history^, ~f=(r: Web.EvalMetrics.record) =>
                    r.id == req_id
                  );
                let armed_ids = List.map(env.timers^, ~f=t => t.id);
                check(
                  int,
                  "both deadlines armed",
                  2,
                  List.length(armed_ids),
                );
                if (ack_first) {
                  deliver_worker_data(
                    worker.js,
                    WorkerServer.Active.encode_response(
                      WorkerServer.ServerMessage.Ack({ request_id: req_id }),
                    ),
                  );
                };
                send(worker.js);
                check(bool, "worker terminated", true, worker.terminated^);
                check(
                  bool,
                  "request cleared",
                  true,
                  Option.is_none(Client.latest_request^),
                );
                check(
                  int,
                  "all deadline timers cleared",
                  0,
                  List.length(env.timers^),
                );
                List.iter(armed_ids, ~f=id =>
                  check(
                    bool,
                    "deadline timer passed to clearTimeout",
                    true,
                    List.mem(env.cleared_timers^, id, ~equal=Int.equal),
                  )
                );
                let after_row =
                  List.find_exn(
                    Web.EvalMetrics.history^, ~f=(r: Web.EvalMetrics.record) =>
                    r.id == req_id
                  );
                switch (after_row.status) {
                | Failure => ()
                | Pending => fail("expected Failure status, got Pending")
                | Success => fail("expected Failure status, got Success")
                | Timeout => fail("expected Failure status, got Timeout")
                };
                check(
                  int,
                  "metrics entries preserved",
                  before_row.entries,
                  after_row.entries,
                );
                check(
                  bool,
                  "metrics req_bytes preserved",
                  true,
                  Core.Byte_units.equal(
                    before_row.req_bytes,
                    after_row.req_bytes,
                  ),
                );
                check(
                  bool,
                  "metrics latency remains None",
                  true,
                  Option.is_none(after_row.latency),
                );
                check(
                  bool,
                  "metrics eval remains None",
                  true,
                  Option.is_none(after_row.eval),
                );
                check(
                  bool,
                  "metrics resp_bytes remains None",
                  true,
                  Option.is_none(after_row.resp_bytes),
                );
                check(
                  list(string),
                  "all cells",
                  keys,
                  List.map(replies^, ~f=fst),
                );
                List.iter(replies^, ~f=((_, result)) =>
                  switch (result) {
                  | Error(ProgramResult.UnknownException(message)) =>
                    check(
                      bool,
                      "diagnostic contains " ++ expected,
                      true,
                      String.is_substring(message, ~substring=expected),
                    )
                  | Ok(_) => fail("expected a decode error, got Ok")
                  | Error(ProgramResult.Timeout) =>
                    fail("expected a decode error, got Timeout")
                  | Error(ProgramResult.EvaulatorError(err)) =>
                    fail(
                      "expected a decode error, got EvaluatorError: "
                      ++ EvaluatorError.show(err),
                    )
                  }
                );
              });
            },
        );
      check_failure("decode the evaluation worker request", worker =>
        WorkerServer.handle_request(
          ~on_evaluate=_ => fail("evaluated a malformed request"),
          ~post=
            msg =>
              deliver_worker_data(
                worker,
                WorkerServer.Active.encode_response(msg),
              ),
          Js.Unsafe.get(event("\001truncated"), "data"),
        )
      );
      check_failure("decode the evaluation worker response", worker =>
        deliver_worker_data(worker, "truncated")
      );
      check_failure(~ack_first=true, "Evaluation worker failed", worker =>
        dispatch_worker_event(worker, "onerror", Js.Unsafe.obj([||]))
      );
    },
  );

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

/* Regression for the #2993 browser bug:
 * 1. Evaluating `-0.0` across the worker boundary must return `-0.0` (displayed
 *    as `-0.0`, not `0.0`).
 * 2. Sending `case -0.0 | -0.0 => true | 0.0 => false end` (where the pattern
 *    literal `-0.0` is folded in the main thread while the scrutinee negation
 *    runs in the worker) must preserve `-0.0` on the pattern across the request
 *    boundary and evaluate to `true` across the full worker path. */
let test_worker_neg_zero_regression = (): test_case(_) =>
  test_case(
    "Worker path: -0.0 evaluation and case pattern preserve -0.0",
    `Quick,
    () => {
      let rt_req = rt_request_of_encoding((module WorkerServer.Active));
      let rt_resp = rt_of_encoding((module WorkerServer.Active));
      let eval_via_worker = (exp: Exp.t): (Exp.t, Exp.t) => {
        let (_, req_val) = request(exp);
        let client_msg =
          WorkerServer.ClientMessage.Evaluate({
            request_id: 1,
            batch: [("cell", req_val)],
          });
        let decoded_req_val = request_cell(rt_req(~clone=true, client_msg));
        let eval_res = WorkerServer.evaluate_sync(decoded_req_val);
        let server_msg =
          WorkerServer.ServerMessage.Result({
            request_id: 1,
            response: [("cell", eval_res)],
            eval_time,
          });
        let (result_exp, _) =
          response_cell(rt_resp(~clone=true, server_msg));
        (decoded_req_val.expr, result_exp);
      };
      /* 1. Evaluating `-0.0` through the worker returns `-0.0`, not `+0.0`. */
      let (_, neg_zero_result) =
        eval_via_worker(
          Exp.fresh(UnOp(Float(Minus), Exp.fresh(Atom(Float(0.0))))),
        );
      let f = extract_float_exp(neg_zero_result);
      check_float_bits("evaluated -0.0", -0.0, f);
      check(
        string,
        "evaluated -0.0 display",
        "-0.0",
        Atom.to_literal(Float(f)),
      );
      /* 2. `case -0.0 | -0.0 => true | 0.0 => false end` with folded pattern
       *    literal `-0.0` and runtime-negated scrutinee `-0.0`. */
      let match_exp =
        Exp.fresh(
          Match(
            Exp.fresh(UnOp(Float(Minus), Exp.fresh(Atom(Float(0.0))))),
            [
              (
                Pat.fresh(Atom(Float(-0.0))),
                Exp.fresh(Atom(Bool(true))),
              ),
              (
                Pat.fresh(Atom(Float(0.0))),
                Exp.fresh(Atom(Bool(false))),
              ),
            ],
          ),
        );
      let (decoded_match_exp, match_result) = eval_via_worker(match_exp);
      /* Verify the decoded request kept -0.0 on the first pattern and +0.0 on
       * the second (before this fix, the first pattern arrived as +0.0). */
      switch (decoded_match_exp.term) {
      | Match(
          _,
          [
            ({ term: Atom(Float(p1)), _ }, _),
            ({ term: Atom(Float(p2)), _ }, _),
          ],
        ) =>
        check_float_bits("decoded pattern 1 (-0.0)", -0.0, p1);
        check_float_bits("decoded pattern 2 (0.0)", 0.0, p2);
      | _ => fail("expected Match with two float patterns in decoded request")
      };
      switch (match_result.term) {
      | Atom(Bool(b)) => check(bool, "case -0.0 evaluates to true", true, b)
      | _ => fail("expected Atom(Bool(true)) result")
      };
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
      test_restarts_counted_on_replacement_creation(),
      test_request_uses_cold_deadline_when_creating_worker(),
      test_worker_onerror_retries_before_failing(),
      test_retired_worker_errors_ignored(),
      test_retired_worker_ack_does_not_cancel_retry(),
      test_worker_decode_failures(),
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
      test_marshal_float_round_trip(),
      test_marshal_traversal_rollback(),
      test_marshal_neg_zero_edge_cases(),
      test_marshal_float_in_state_and_program(),
      test_marshal_deep_neg_zero(),
      test_worker_neg_zero_regression(),
      test_eval_time_round_trips(),
      test_span_yojson(),
      test_isomorphic(~name="Marshal", (module WorkerServer.MarshalEncoding)),
      test_isomorphic(~name="Direct", (module WorkerServer.DirectEncoding)),
      test_isomorphic(~name="Sexp", (module WorkerServer.SexpEncoding)),
    ],
  ),
];
