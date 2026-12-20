let pending_ids: StaticsBase.Map.t => list(Util.Id.t);
let remove_streamed_ids:
  (IncrEval.outbox(EvaluatorState.t), list(Util.Id.t)) => list(Util.Id.t);
