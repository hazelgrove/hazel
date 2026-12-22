open Util;

/**
  The result of a program evaluation. Includes the {!type:EvaluatorResult.t},
  the {!type:EvaluatorState}, and the tracked hole instance information
  ({!type:HoleInstanceInfo.t}). Constructed by {!val:Program.get_result}.
 */
[@deriving (show({ with_path: false }), sexp, yojson)]
type inner = {
  /* a value the eval worker shipped may be pruned: closure environments
     emptied, large parts elided as holes (see TermPrune.has_elision) */
  result: Exp.t,
  state: EvaluatorState.t,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type error =
  | Timeout
  | EvaulatorError(EvaluatorError.t)
  | UnknownException(string);

[@deriving (show({ with_path: false }), sexp, yojson)]
type pending_phase =
  | AwaitingWorkerAck
  | Evaluating;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t('a) =
  | ResultOk('a)
  | ResultFail(error)
  | ResultPending(pending_phase);

let awaiting_worker_ack = ResultPending(AwaitingWorkerAck);
let evaluating = ResultPending(Evaluating);
