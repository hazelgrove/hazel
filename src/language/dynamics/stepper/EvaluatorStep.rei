/* This .rei file is here to protect you. The get_status function in particular
   does more bookkeeping than you might expect it to - particularly around stepper
   filters. Expose other functions from within EvaluatorStep.re at your own peril. */

[@deriving (show({with_path: false}), sexp, yojson)]
type step;

[@deriving (show({with_path: false}), sexp, yojson)]
type persistent;

[@deriving (show({with_path: false}), sexp, yojson)]
type status =
  | AutoStep(step)
  | AvailableSteps(list(step)); // No automatic steps

let get_status:
  (~settings: CoreSettings.t, Exp.t, Environment.t(Exp.t)) => status;

let refresh_step:
  (~settings: CoreSettings.t, Exp.t, Environment.t(Exp.t), persistent) =>
  option((FilterAction.action, step));

let persist: step => persistent;

// INVARIANT: this take_step function should never return an expression with closures.
let take_step: step => option(Exp.t);

/* Returns visible steps ending in false. Automatic reductions also count
   toward the step limit. */
let replay_failed_test:
  (~settings: CoreSettings.t, ~step_limit: int=?, Exp.t) =>
  option(list(Exp.t));

let get_step_id: step => Id.t;

let get_step_kind: step => Transition.step_kind;
