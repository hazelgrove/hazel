open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Poly;

/* Live/batch parity for the observation trace
 * (plans/observation-trace.md): state.probes is maintained incrementally
 * by ObsTrace.fold_step as events are recorded, and replaying the same
 * events through the batch ObsTrace.assemble must reproduce it exactly
 * (modulo mint-time metadata: seq counter and wall-clock time — sample
 * `id` is a content hash and must agree). One transition, two drivers.
 *
 * Fresh evaluations only: incremental reuse replays cached SAMPLES via
 * append but not their events (cache entries are cleared transient), so
 * fold parity under ~prev is a slice-3 concern (samples-as-data compose
 * in the same accumulator there). */

let eval_both = (code: string): (Sample.Map.t, Sample.Map.t) => {
  let (_term, elaborated, _info_map, targets) = parse_with_probes(code);
  let (_, state) =
    Evaluator.evaluate(
      ~eval_info=EvalInfo.of_targets(targets),
      ~env=Builtins.env_init,
      elaborated,
    );
  let inline = EvaluatorState.get_probes(state);
  let folded = ObsTrace.assemble(List.rev(state.obs_trace));
  (inline, folded);
};

let frame_key = (f: option(CallStack.frame)) =>
  Option.map(~f=(f: CallStack.frame) => (f.id, f.fn_def_id), f);

let sample_eq = (a: Sample.t, b: Sample.t): bool =>
  Id.equal(a.syntax_id, b.syntax_id)
  && DHExp.fast_equal(a.value, b.value)
  && List.equal(
       Id.equal,
       CallStack.ids_of_stack(a.call_stack),
       CallStack.ids_of_stack(b.call_stack),
     )
  && a.args == b.args
  && frame_key(a.frame) == frame_key(b.frame)
  && a.step_start == b.step_start
  && a.step_end == b.step_end
  && a.origin == b.origin;

let describe = (s: Sample.t): string =>
  Printf.sprintf(
    "{id=%s depth=%d steps=[%d,%d] args=%b frame=%b}",
    Id.to_string(s.syntax_id),
    List.length(s.call_stack),
    s.step_start,
    s.step_end,
    Option.is_some(s.args),
    Option.is_some(s.frame),
  );

let check_parity = (label: string, code: string) => {
  let (inline, folded) = eval_both(code);
  let keys = Id.Map.keys;
  check(
    int,
    label ++ ": same probe ids",
    List.length(keys(inline)),
    List.length(keys(folded)),
  );
  List.iter(
    ~f=
      id => {
        let get = m => Id.Map.find(m, id) |> Option.value(~default=[]);
        let (si, sf) = (get(inline), get(folded));
        if (List.length(si) != List.length(sf)
            || !List.for_all2_exn(si, sf, ~f=sample_eq)) {
          fail(
            label
            ++ ": mismatch at probe "
            ++ Id.to_string(id)
            ++ "\n  inline: "
            ++ String.concat(~sep=" ", List.map(~f=describe, si))
            ++ "\n  folded: "
            ++ String.concat(~sep=" ", List.map(~f=describe, sf)),
          );
        };
      },
    keys(inline),
  );
};

let parity = (label, code) =>
  test_case(label, `Quick, () => check_parity(label, code));

/* While a span is open, no span with its syntax id and call path can open. */
let unique_open_spans = events => {
  let step = (acc: ObsTrace.fold, event: ObsTrace.event) => {
    switch (event) {
    | SpanOpen({ syntax_id, stack, _ }) =>
      if (List.exists(acc.opens, ~f=(o: ObsTrace.open_span) =>
            Id.equal(syntax_id, o.syntax_id)
            && CallStack.equal(stack, o.stack)
          )) {
        failf(
          "Two spans open for %s on the same call path",
          Id.to_string(syntax_id),
        );
      }
    | SpanClose(_)
    | Minted(_)
    | CallEnter(_) => ()
    };
    ObsTrace.fold_step(acc, event);
  };
  let final = List.fold(events, ~init=ObsTrace.init, ~f=step);
  List.is_empty(final.opens);
};

let trace = term => {
  let (eval_info, elab) = prepare_with_all_probes(term);
  let (_, state) =
    Evaluator.evaluate(~eval_info, ~env=Builtins.env_init, elab);
  List.rev(state.obs_trace);
};

let span_law = {
  let options = {
    ...Programs.running,
    stuck: true,
    shadows: true,
  };
  let observed = QuickAndSlow.aim(~minimum=150, "programs with spans");
  let observed_trace = term => {
    let events = trace(term);
    if (List.exists(
          events,
          ~f=
            fun
            | ObsTrace.SpanOpen(_) => true
            | SpanClose(_)
            | Minted(_)
            | CallEnter(_) => false,
        )) {
      QuickAndSlow.reach(observed);
    };
    events;
  };
  QuickAndSlow.law(
    ~aims=[observed],
    ~quick=9,
    ~slow_cases=Programs.arb(options),
    ~count=250,
    "A probe has at most one open span per call path",
    Programs.arb({
      ...options,
      size: 2,
      quotations: false,
    }),
    term =>
    unique_open_spans(observed_trace(term))
  );
};

/* The open-span law allows separate visits. Here the source contains one
   visit, even when a consumer embeds its result in another expression. */
let consume_once = {
  let programs = {
    open QCheck.Gen;
    let+ call = oneof_list(["h(1)", "1 |> h", "h(?)", "h(1 + 2)"])
    and+ callee =
      oneof_list(["?", "if ? then (fun n -> n) else (fun n -> 0)"])
    and+ depth = int_range(1, 4)
    and+ fields = bool;
    let rec pass = (n, arg) =>
      n == 0 ? arg : pass(n - 1, "g(" ++ arg ++ ")");
    let value = pass(depth, "^^probe(" ++ call ++ ")");
    "let h : Int -> Int = "
    ++ callee
    ++ " in let take = fun (x : Int, y : Int) -> y in "
    ++ "let g : Int -> Int = take(0, _) in "
    ++ (fields ? "to_lvs((a = " ++ value ++ ", b = 2))" : value);
  };
  QuickAndSlow.law(
    ~quick=5,
    ~count=48,
    "Passing a probed result through partial calls preserves its one sample",
    QCheck.make(~print=Fn.id, programs),
    code =>
    List.length(get_all_samples(code)) == 1
  );
};

let tests = (
  "ObsTraceShadow",
  [
    parity("simple call", {|let f = fun x -> x + 1
in ^^probe(f(5))|}),
    parity(
      "recursion, two probes",
      {|let fact = fun x -> if x < 2 then 1 else ^^probe(x) * ^^probe(fact(x - 1))
in fact(4)|},
    ),
    parity(
      "call through a cast",
      {|let add = fun (a, b) -> a + b in
let mk: Int -> (Int -> Int) = fun a -> add(a, _) in
let apply = fun (f, x) -> ^^probe(f(x)) in
apply(mk(1), 5)|},
    ),
    parity(
      "partial application through annotation",
      {|let setCell: (Int, Int) -> Int = fun (g, x) -> g + x in
let updateGrove = fun (m, f) -> ^^probe(f(m)) in
updateGrove(10, setCell(_, 5))|},
    ),
    parity(
      "higher-order, multiple calls",
      {|let apply = fun (f, x) -> ^^probe(f(x))
in [apply(fun a -> a + 1, 1), apply(fun a -> a * 2, 2)]|},
    ),
    parity(
      "nested probes",
      {|let f = fun x -> ^^probe(x + 1)
in ^^probe(f(^^probe(f(1))))|},
    ),
  ]
  @ span_law
  @ consume_once,
);
