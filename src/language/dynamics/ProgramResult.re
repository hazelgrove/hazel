open Util;

/**
  The result of a program evaluation. Includes the {!type:EvaluatorResult.t},
  the {!type:EvaluatorState}, and the tracked hole instance information
  ({!type:HoleInstanceInfo.t}). Constructed by {!val:Program.get_result}.
 */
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

let awaiting_worker_ack = ResultPending(AwaitingWorkerAck);
let evaluating = ResultPending(Evaluating);

let depth_message =
  fun
  | Checking => "This program is nested too deeply to be checked"
  | Evaluation => "This program is nested too deeply to be evaluated";
