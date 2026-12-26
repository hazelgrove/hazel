/* JS side of the release worker benchmark. Prepare once outside the timer.
   Every repetition sends a fresh evaluation, never a previous cache. */
open Language;
open WorkerServer;

let ready = message =>
  switch (Active.decode_response(message)) {
  | Ready(max) => SInt.set_max_value(max)
  /* The first message is the handler installation barrier. */
  | _ => failwith("Missing worker Ready")
  };

let prepare = source => {
  let text = Js.to_string(source) |> Util.StringUtil.strip_final_newline;
  let segment = Haz3lcore.FastParse.of_text(~root=Exp, text) |> Option.get;
  let (expr, eval_info_map) =
    StandaloneProgram.prepare(Haz3lcore.MakeTerm.go(segment).term);
  let cell = {
    Request.expr,
    eval_info_map,
    prev: IncrEval.empty,
  };
  request_id =>
    Active.encode_request(
      Evaluate({
        request_id,
        batch: [("cell", cell)],
      }),
    );
};

let elapsed = (message, request_id, expected) =>
  switch (Active.decode_response(message)) {
  | Ack(_)
  | Stream(_) => Js.float(-1.)
  | Result({
      request_id: id,
      response: [("cell", Ok((value, _)))],
      eval_time,
    })
      when id == request_id =>
    let actual =
      switch (value.term) {
      | Atom(Int(n)) => Util.Bigint.to_string(n)
      | ListLit((xs, _)) => string_of_int(List.length(xs))
      /* A stuck term or a value of the wrong type is a failed measurement. */
      | _ => failwith("Unexpected value")
      };
    if (!String.equal(actual, Js.to_string(expected))) {
      failwith("Unexpected result " ++ actual);
    };
    Js.float(Core.Time_ns.Span.to_ms(eval_time));
  /* A failed evaluation or an unrelated request cannot supply a timing. */
  | _ => failwith("Unmatched worker result")
  };

Js.export("ready", Js.wrap_callback(ready));
Js.export("prepare", Js.wrap_callback(prepare));
Js.export("elapsed", Js.wrap_callback(elapsed));
