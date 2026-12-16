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
  let keys = m => m |> Id.Map.to_alist |> List.map(~f=fst);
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
      "call through an arrow cast",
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
    parity(
      "tuple-bound mutual recursion",
      {|let (f, g) = (^^probe(fun n -> if n == 0 then 0 else g(n - 1)), fun n -> f(n)) in f(3)|},
    ),
    test_case(
      "rejects duplicate open span under same (id, stack)",
      `Quick,
      () => {
        let syntax_id = Id.mk();
        let value = Exp.fresh(Tuple([]));
        let events: list(ObsTrace.event) = [
          SpanOpen({
            syntax_id,
            stack: [],
            step: 0,
          }),
          SpanOpen({
            syntax_id,
            stack: [],
            step: 1,
          }),
          SpanClose({
            syntax_id,
            value,
            env: Environment.empty,
            spec: Sample.empty_capture_spec,
            step: 2,
          }),
          SpanClose({
            syntax_id,
            value,
            env: Environment.empty,
            spec: Sample.empty_capture_spec,
            step: 3,
          }),
        ];
        check_raises(
          "duplicate SpanOpen",
          Failure(
            "ObsTrace.assemble: span opened twice for "
            ++ Id.to_string(syntax_id)
            ++ " under the same call stack",
          ),
          () =>
          ignore(ObsTrace.assemble(events))
        );
      },
    ),
  ],
);
