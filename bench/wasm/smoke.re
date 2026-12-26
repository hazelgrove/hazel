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
    | _ => failwith("Expected one passing test and a print of 2.0")
    }
  | _ => failwith("Expected 6 * 7 to give 42")
  };

let expected = ref(None);

let request = message => {
  switch (Active.decode_response(message)) {
  | Ready(max) => SInt.set_max_value(max)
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
  let term = Haz3lcore.Parser.to_term(program, ~root=Exp) |> Option.get;
  let (expr, eval_info_map) = StandaloneProgram.prepare(term);
  let cell = {
    Request.expr,
    eval_info_map,
    prev: IncrEval.empty,
  };
  expected := Some(steps(evaluate_sync(cell)));
  Active.encode_request(
    Evaluate({
      request_id: 1,
      batch: [("cell", cell)],
    }),
  );
};

let check = message =>
  switch (Active.decode_response(message)) {
  | Ack({ request_id: 1 }) => Js._false
  | Result({ request_id: 1, response: [("cell", result)], _ })
      when Option.equal(Int.equal, expected^, Some(steps(result))) => Js._true
  | _ =>
    failwith("Expected the worker and page to take the same number of steps")
  };

Js.export("request", Js.wrap_callback(request));
Js.export("check", Js.wrap_callback(check));
