[@deriving (show({ with_path: false }), sexp, yojson)]
type inner = {
  result: Exp.t,
  state: EvaluatorState.t,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type error =
  | Timeout
  | EvaulatorError(EvaluatorError.t)
  | UnknownException(string)
  | StackOverflow;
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
