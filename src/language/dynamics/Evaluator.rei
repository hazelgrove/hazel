// INVARIANT: this evaluate function should never return an expression with closures.

let evaluate:
  (
    ~prev: EvaluatorState.incr_eval=?,
    ~eval_info: EvalInfo.t=?,
    ~env: Environment.t(Exp.t),
    Exp.t
  ) =>
  (Exp.t, EvaluatorState.t);

/* evaluate, also returning the work done: the steps the trampoline
   actually took, a reused result counting as one. Unlike the state's
   step_count, it drops when results are reused. For Test_PerfBudgets. */
let evaluate_counting_trampoline_steps:
  (
    ~prev: EvaluatorState.incr_eval=?,
    ~eval_info: EvalInfo.t=?,
    ~env: Environment.t(Exp.t),
    Exp.t
  ) =>
  ((Exp.t, EvaluatorState.t), int);

/* evaluate_counting_trampoline_steps under a step limit: None if the
   program has not finished after step_limit steps. One evaluation both
   guards against a program that diverges and counts the work of one that
   does not (bench/perf_work.re). */
let evaluate_counting_trampoline_steps_limited:
  (
    ~step_limit: int,
    ~prev: EvaluatorState.incr_eval=?,
    ~eval_info: EvalInfo.t=?,
    ~env: Environment.t(Exp.t),
    Exp.t
  ) =>
  option(((Exp.t, EvaluatorState.t), int));

module Limited: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type result =
    | LimitedCompleted((Exp.t, EvaluatorState.t))
    | StepLimitExceeded;

  let evaluate:
    (
      ~step_limit: int,
      ~prev: EvaluatorState.incr_eval=?,
      ~eval_info: EvalInfo.t=?,
      ~env: Environment.t(Exp.t),
      ~reuse_map: IncrEval.reuse_map=?,
      ~outbox: ref(IncrEval.outbox(EvaluatorState.t))=?,
      Exp.t
    ) =>
    result;
};

module Yielding: {
  type t;

  let step_count: t => int;

  let drain_outbox: t => IncrEval.outbox(EvaluatorState.t);

  type result =
    | EvaluationCompleted((Exp.t, EvaluatorState.t))
    | EvaluationYielded(t);

  let start:
    (
      ~prev: EvaluatorState.incr_eval=?,
      ~eval_info: EvalInfo.t=?,
      ~env: Environment.t(Exp.t),
      ~reuse_map: IncrEval.reuse_map=?,
      ~reuse_stream: IncrEval.t(EvaluatorState.t)=?,
      Exp.t
    ) =>
    t;

  let run_slice: (~step_budget: int, t) => result;
};
