/* The page side of smoke.js. Check the actual wire format against the
   same evaluation on the JS page, using the range advertised by the worker. */
open Language;
open WorkerServer;

let steps = (result: Response.value) =>
  switch (result) {
  | Ok(({ term: Atom(Int(n)), _ }, state))
      when String.equal(Util.Bigint.to_string(n), "42") =>
    switch (TestMap.to_list(state.tests), Sample.Map.prints(state.probes)) {
    | (
        [(_, [{ status: Pass, _ }])],
        [{ value: { term: Atom(Float({ f })), _ }, _ }],
      )
        when Float.equal(f, 2.) =>
      state.step_count
    /* Only one test and one print are observable here. */
    | _ => failwith("Expected one passing test and a print of 2.0")
    }
  /* Any other value or worker error fails this program. */
  | _ => failwith("Expected 6 * 7 to give 42")
  };

let cell = program => {
  let term = Haz3lcore.Parser.to_term(program, ~root=Exp) |> Option.get;
  let (expr, eval_info_map) = StandaloneProgram.prepare(term);
  (
    program,
    {
      Request.expr,
      eval_info_map,
      prev: IncrEval.empty,
    },
  );
};

/* These all used to disagree across the wire. Include successful
   conversions at the worker limits so rejecting everything cannot pass. */
let conversions = [
  ("sint_of_float(3000000000.0)", None),
  ("sint_of_float(infinity)", None),
  ("sint_of_float(nan)", None),
  ({|sint_of_string("")|}, None),
  ({|sint_of_string("0x")|}, None),
  ({|sint_of_string("0x7fffffff")|}, None),
  ({|sint_of_string("0xffffffff")|}, None),
  ({|sint_of_string("0x40000000")|}, None),
  ("sint_of_float(-1073741824.75)", Some(-1073741824)),
  ({|sint_of_string("0x3fffffff")|}, Some(1073741823)),
];

let check_batch = (response: Response.t) =>
  switch (response) {
  | [(_, first), ...rest] =>
    List.iter2(
      ((program, expected), (key, result: Response.value)) => {
        assert(String.equal(program, key));
        switch (expected, result) {
        | (
            None,
            Ok(({ term: Ap(_, { term: BuiltinFun(_), _ }, _), _ }, _)),
          ) =>
          ()
        | (Some(n), Ok(({ term: Atom(SInt(i)), _ }, _)))
            when Int.equal(n, i) =>
          ()
        /* A conversion must return the specified number or stay stuck. */
        | _ => failwith("Unexpected result for " ++ program)
        };
      },
      conversions,
      rest,
    );
    steps(first);
  | [] => failwith("Empty response")
  };

let expected = ref(None);

let request = message => {
  switch (Active.decode_response(message)) {
  | Ready(max) => SInt.set_max_value(max)
  /* No request was sent before Ready. */
  | _ => failwith("Expected worker startup message")
  };
  /* Exercise whole floats, the first Int above the worker's limit, and
     a Nat too large to be an immediate on either engine. */
  let above =
    Util.Bigint.(of_int(SInt.max_value()) + one) |> Util.Bigint.to_string;
  let program =
    "print(2.0); test 2.0 +. 1.0 ==. 3.0 && int_of_sint(max_sint) + 1 == "
    ++ above
    ++ " && (use Nat in 999999999999999999999999 + 1 == 1000000000000000000000000) end; 6 * 7";
  let batch = [
    cell(program),
    ...List.map(((code, _)) => cell(code), conversions),
  ];
  expected :=
    Some(
      check_batch(
        List.map(((key, c)) => (key, evaluate_sync(c)), batch),
      ),
    );
  Active.encode_request(
    Evaluate({
      request_id: 1,
      batch,
    }),
  );
};

let check = message =>
  switch (Active.decode_response(message)) {
  | Ack({ request_id: 1 }) => Js._false
  | Result({ request_id: 1, response, _ })
      when Option.equal(Int.equal, expected^, Some(check_batch(response))) => Js._true
  /* Only our ack and matching final result are expected for this short batch. */
  | _ =>
    failwith("Expected the worker and page to take the same number of steps")
  };

Js.export("request", Js.wrap_callback(request));
Js.export("check", Js.wrap_callback(check));
