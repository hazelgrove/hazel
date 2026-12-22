let pending_ids: StaticsBase.Map.t => list(Util.Id.t);
let remove_streamed_ids:
  (IncrEval.outbox(EvaluatorState.t), list(Util.Id.t)) => list(Util.Id.t);

/* [pending_ids] without its memo. */
let pending_ids_uncached: StaticsBase.Map.t => list(Id.t);

/* Mirrors the "Eval progress" setting: when off, nothing renders the
   pending-eval highlight, so callers skip the worklist. */
let compute_enabled: ref(bool);
