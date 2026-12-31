[@deriving (show({ with_path: false }), sexp, yojson)]
type inner = {
  result: Exp.t,
  state: EvaluatorState.t,
};
/* What the stack did not suffice for */
[@deriving (show({ with_path: false }), sexp, yojson)]
type stage =
  | Checking
  | Evaluation;
[@deriving (show({ with_path: false }), sexp, yojson)]
type error =
  | Timeout
  | NestedTooDeeply(stage)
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
let awaiting_worker_ack: t('a);
let evaluating: t('a);
let depth_message: stage => string;
