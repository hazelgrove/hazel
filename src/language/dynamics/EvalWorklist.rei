/* The ids still waiting, as a set: each batch of results takes out what it
   finished. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Util.Id.Map.t(unit);
let pending_ids: StaticsBase.Map.t => t;
/* `finished`: what earlier batches of the same request finished, whose ids are
   gone from the worklist already. */
let remove_streamed_ids:
  (
    ~finished: IncrEval.outbox(EvaluatorState.t)=?,
    IncrEval.outbox(EvaluatorState.t),
    t
  ) =>
  t;
