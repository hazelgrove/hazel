let is_chain: Exp.t => bool;
let is_inside_function: (StaticsBase.Map.t, Info.t) => bool;
let is_top_level_leaf: (StaticsBase.Map.t, Util.Id.t, Info.t) => bool;
let pending_ids: StaticsBase.Map.t => list(Util.Id.t);
let remove_streamed_ids:
  (IncrEval.outbox(EvaluatorState.t), list(Util.Id.t)) => list(Util.Id.t);
