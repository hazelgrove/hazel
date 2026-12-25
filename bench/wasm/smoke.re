/* The page side of smoke.js. Keep the protocol and the representation of
   values in OCaml, so a change to either reaches this check too. */
open Language;
open WorkerServer;

let request = {
  /* A JS number like 2.0 must arrive as a Wasm float. */
  let program = "if 2.0 +. 1.0 ==. 3.0 then 6 * 7 else 0";
  let term = Haz3lcore.Parser.to_term(program, ~root=Exp) |> Option.get;
  let (expr, eval_info_map) = StandaloneProgram.prepare(term);
  Active.encode_request(
    Evaluate({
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
    }),
  );
};

let check = message =>
  switch (Active.decode_response(message)) {
  | Ack({ request_id: 1 }) => Js._false
  | Result({
      request_id: 1,
      response: [("cell", Ok(({ term: Atom(Int(n)), _ }, _)))],
      _,
    })
      when String.equal(Util.Bigint.to_string(n), "42") => Js._true
  | _ => failwith("Expected the worker to evaluate 6 * 7 to 42")
  };

Js.export("request", request);
Js.export("check", Js.wrap_callback(check));
