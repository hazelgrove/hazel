let update_reuse_map_after_effects:
  (
    ~rhs_reused: Id.t => bool,
    ~reuse_map: IncrEval.reuse_map,
    list(EvaluatorState.effect)
  ) =>
  IncrEval.reuse_map;

/* ~same_program_term: pass it to the evaluation this pass is for too, which then need
   not compare again. */
let reuse_pass:
  (
    ~same_program_term: IncrEval.same_program_term=?,
    ~prev: EvaluatorState.incr_eval=?,
    ~eval_info: EvalInfo.t=?,
    ~env: Environment.t(Exp.t),
    ~reuse_map: IncrEval.reuse_map=?,
    Exp.t
  ) =>
  IncrEval.t(EvaluatorState.t);
