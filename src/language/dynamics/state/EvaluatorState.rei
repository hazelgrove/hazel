type t = {
  initial_step_count: int,
  theorems: list((Util.Id.t, string, Environment.t(Exp.t), Exp.t)),
  tests: TestMap.t,
  probes: Sample.Map.t,
  obs_opens: list(ObsTrace.open_span),
  obs_trace: list(ObsTrace.event),
  step_count: int,
  incr_eval,
}
[@deriving (show({ with_path: false }), sexp, yojson)]
and incr_eval = IncrEval.t(t);
type effect =
  | RecordTest(TestMap.instance_report)
  | RecordStackFrame(option(string), option(DHExp.t), option(Util.Id.t))
  /* The argument of a partial application, which is the one written at the
     call, if this comes to a call (RecordStackFrame) */
  | RecordPartialArg(DHExp.t)
  | RecordPatMatch({
      pat: Pat.t,
      rhs: DHExp.t,
      samples: PatternMatch.sample_closures,
    })
  | RecordTheorem(Util.Id.t, string, Environment.t(Exp.t), Exp.t)
  | RecordPrint(DHExp.t);
let empty: t;
let get_step_count: t => int;
let append: (t, t) => t;
let enter: t => t;
let leave: (t, t) => t;
let rebase: t => t;
let clear_transient: t => t;
let record_event: (t, ObsTrace.event) => t;
let get_tests: t => TestMap.t;
let get_probes: t => Sample.Map.t;
let get_theorems:
  t => list((Util.Id.t, string, Environment.t(Exp.t), Exp.t));
let get_incr_eval: t => incr_eval;
/* Call-site comparisons made in looking for a pinned call, for tests. */
let pin_comparisons: ref(int);
let update:
  (
    EvalInfo.t,
    t,
    CallStack.t,
    list(Util.Id.t),
    Environment.t(Exp.t),
    DHExp.t,
    list(effect)
  ) =>
  (CallStack.t, list(Util.Id.t), t);
let update_reuse_map_after_effects:
  (
    ~rhs_reused: Util.Id.t => bool,
    ~reuse_map: IncrEval.reuse_map,
    list(effect)
  ) =>
  IncrEval.reuse_map;
