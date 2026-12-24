/* The parts a program goes through between its text and its result, each on its
   own, to find how deep a program each can take before the stack overflows
   (docs/performance.md, "Depth").

   A part would hide the limits of those after it if they all ran in turn. So
   `inputs` runs them all once, in a node with a huge stack, and gives what each
   starts from, marshalled; the browser then runs one of them on that. */

open Haz3lcore;
open Language;

let settings = CoreSettings.on;

/* --- Programs of depth n --- */

let repeat = (n: int, f: int => string): string =>
  String.concat("", List.init(n, f));

let program = (family: string, n: int): string =>
  switch (family) {
  | "let" => EditorWork.let_chain(n)
  | "parens" => String.make(n, '(') ++ "1" ++ String.make(n, ')')
  | "plus" => "1" ++ repeat(n, _ => " + 1")
  | "cons" => repeat(n, _ => "1 :: ") ++ "[]"
  | "fun" => repeat(n, i => Printf.sprintf("fun x%d -> ", i)) ++ "x0"
  | "case" =>
    repeat(n, i => Printf.sprintf("case %d | 0 => 0 | _ => ", i + 1))
    ++ "1"
    ++ repeat(n, _ => " end")
  | _ => failwith("depth: no family " ++ family)
  };

/* --- The parts --- */

type part = {
  name: string,
  run: Obj.t => unit,
};

let part = (name: string, run: 'input => 'output): part => {
  name,
  run: input => ignore(Sys.opaque_identity(run(Obj.obj(input)))),
};

type evaluated = (Exp.t, EvaluatorState.t);

let make_term = (z: Zipper.t): Exp.t =>
  fst(MakeTerm.from_zip_for_sem_with_completion(z, ~root=Exp)).term;

let statics = (term: Exp.t): (Statics.Map.t, Exp.t) =>
  Statics.mk(settings, Builtins.ctx_init(Some(Int)), term);

let syntax = (z: Zipper.t): CachedSyntax.t => CachedSyntax.init(z);

let eval_info = ((program, info_map): (Exp.t, Statics.Map.t)): EvalInfo.t =>
  EvalInfo.of_info_map(~targets=Id.Map.empty, ~program, info_map);

/* As the worker does: in slices. */
let evaluate = ((expr, eval_info): (Exp.t, EvalInfo.t)): evaluated => {
  let rec go = evaluation =>
    switch (Evaluator.run_yielding_slice(~step_budget=5000, evaluation)) {
    | EvaluationCompleted(result) => result
    | EvaluationYielded(evaluation) => go(evaluation)
    };
  go(
    Evaluator.start_yielding_evaluation(
      ~eval_info,
      ~env=Builtins.env_init,
      expr,
    ),
  );
};

let reuse =
    ((expr, eval_info, prev): (Exp.t, EvalInfo.t, EvaluatorState.incr_eval)) =>
  ReusePass.reuse_pass(~prev, ~eval_info, ~env=Builtins.env_init, expr);

let print = (e: Exp.t): Zipper.t =>
  ExpToSegment.exp_to_segment(
    e,
    ~settings=ExpToSegment.Settings.of_core(~inline=false, settings),
  )
  |> PrettySegment.prettify
  |> Zipper.unzip;

let page_parts: list(part) = [
  part("parse", EditorWork.zipper_of),
  part("make term", make_term),
  part("statics + elaboration", statics),
  part("syntax cache", syntax),
  part("save", (z: Zipper.t) => PersistentZipper.persist(z)),
  part("fast_equal", ((a, b): (Exp.t, Exp.t)) => Exp.fast_equal(a, b)),
  part("annotation_trace", Exp.annotation_trace),
  part("eval info", eval_info),
  part("encode request", WorkerServer.Active.encode_request),
  part("decode response", WorkerServer.Active.decode_response),
  part("collect stream", (e: Exp.t) =>
    StreamCollector.collect_stream_state(IncrEval.empty_outbox, e)
  ),
  part("print result", print),
  part("print program", print),
];

let worker_parts: list(part) = [
  part("decode request", WorkerServer.Active.decode_request),
  part("evaluate", evaluate),
  part("reuse pass", reuse),
  part("encode response", WorkerServer.Active.encode_response),
];

/* What each part starts from, for one program. */
let inputs = (text: string): list((string, Obj.t)) => {
  let copy = (x: 'a): 'a =>
    Marshal.from_string(Marshal.to_string(x, []), 0);
  let z = EditorWork.zipper_of(text);
  let term = make_term(z);
  let (info_map, elab) = statics(term);
  /* Contexts hold functions, which cannot be marshalled. */
  let info_map =
    Id.Map.filter_map(info_map, ~f=Info.map_ctx(_ => Some(Ctx.empty)));
  let eval_info = eval_info((elab, info_map));
  let request =
    WorkerServer.ClientMessage.Evaluate({
      request_id: 0,
      batch: [
        (
          "",
          {
            expr: elab,
            eval_info_map: eval_info,
            prev: IncrEval.empty,
          },
        ),
      ],
    });
  let (value, state) = evaluate((elab, eval_info));
  let response =
    WorkerServer.ServerMessage.Result({
      request_id: 0,
      response: [("", Ok((value, state)))],
      eval_time: Core.Time_ns.Span.zero,
    });
  [
    ("parse", Obj.repr(text)),
    ("make term", Obj.repr(z)),
    ("statics + elaboration", Obj.repr(term)),
    ("syntax cache", Obj.repr(z)),
    ("draw", Obj.repr(z)),
    ("save", Obj.repr(z)),
    ("fast_equal", Obj.repr((elab, copy(elab)))),
    ("annotation_trace", Obj.repr(elab)),
    ("eval info", Obj.repr((elab, info_map))),
    ("encode request", Obj.repr(request)),
    (
      "decode request",
      Obj.repr(WorkerServer.Active.encode_request(request)),
    ),
    ("evaluate", Obj.repr((elab, eval_info))),
    ("reuse pass", Obj.repr((copy(elab), eval_info, state.incr_eval))),
    ("encode response", Obj.repr(response)),
    (
      "decode response",
      Obj.repr(WorkerServer.Active.encode_response(response)),
    ),
    ("collect stream", Obj.repr(elab)),
    ("print result", Obj.repr(value)),
    ("print program", Obj.repr(term)),
  ];
};

/* --- Running one --- */

module Js = Js_of_ocaml.Js;

/* depthRun(part, input): "ok", or what it raised. The input is an ArrayBuffer
   with the marshalled value. */
let install = (parts: list(part)): unit =>
  Js.Unsafe.set(
    Js.Unsafe.global,
    "depthRun",
    Js.wrap_callback((name, input) => {
      let name = Js.to_string(name);
      let { run, _ } = List.find((p: part) => p.name == name, parts);
      let input: Obj.t =
        Marshal.from_string(
          Js_of_ocaml.Typed_array.String.of_arrayBuffer(input),
          0,
        );
      Js.string(
        switch (run(input)) {
        | () => "ok"
        | exception Stack_overflow => "stack overflow"
        | exception exn => "raised " ++ Printexc.to_string(exn)
        },
      );
    }),
  );
