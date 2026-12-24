module Js = Js_of_ocaml.Js;
[@deriving (show, sexp, yojson)]
type key = string;
module Request: {
  [@deriving (show, sexp, yojson)]
  type value = {
    expr: Language.Exp.t,
    eval_info_map: Language.EvalInfo.t,
    prev: Language.EvaluatorState.incr_eval,
  };
  [@deriving (show, sexp, yojson)]
  type batch = list((key, value));
  [@deriving (show, sexp, yojson)]
  type t = {
    request_id: int,
    batch,
  };
};
module Response: {
  [@deriving (show, sexp, yojson)]
  type value =
    Util.Result.t(
      (Language.Exp.t, Language.EvaluatorState.t),
      Language.ProgramResult.error,
    );
  [@deriving (show, sexp, yojson)]
  type t = list((string, value));
};
module ClientMessage: {
  [@deriving (show, sexp, yojson)]
  type t =
    | Evaluate(Request.t);
};
module ServerMessage: {
  [@deriving (show, sexp, yojson)]
  type reuse_predictions =
    list((key, Language.IncrEval.t(Language.EvaluatorState.t)));
  [@deriving (show, sexp, yojson)]
  type stream_update = Language.IncrEval.outbox(Language.EvaluatorState.t);
  [@deriving (show, sexp, yojson)]
  type ack = {request_id: int};
  [@deriving (show, sexp, yojson)]
  type reuse_plan = {
    request_id: int,
    initial: reuse_predictions,
  };
  [@deriving (show, sexp, yojson)]
  type stream = {
    request_id: int,
    key,
    update: stream_update,
  };
  [@deriving (show, sexp, yojson)]
  type result = {
    request_id: int,
    response: Response.t,
    eval_time: Util.TimeUtil.span,
  };
  [@deriving (show, sexp, yojson)]
  type t =
    | Ack(ack)
    | ReusePlan(reuse_plan)
    | Stream(stream)
    | Result(result)
    | Coverage(string);
};
[@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
type encoding =
  | Direct
  | Marshal
  | Sexp;
module type ENCODING = {
  type request;
  type response;
  let encode_request: ClientMessage.t => request;
  let decode_request: request => ClientMessage.t;
  let encode_response: ServerMessage.t => response;
  let decode_response: response => ServerMessage.t;
  let size_request: request => Core.Byte_units.t;
  let size_response: response => Core.Byte_units.t;
};
module DirectEncoding: ENCODING;
module MarshalEncoding: ENCODING;
module SexpEncoding: ENCODING;
let module_of_encoding: encoding => (module ENCODING);
module Active = MarshalEncoding;
let evaluate_sync: Request.value => Response.value;
type evaluation_start =
  | Yielding(Language.Evaluator.yielding_evaluation)
  | CompletedImmediately(Response.value);
type running = {
  request_id: int,
  key,
  remaining: Request.batch,
  completed: Response.t,
  evaluation: Language.Evaluator.yielding_evaluation,
  unsent: Core.Time_ns.Span.t,
  last_send: Core.Time_ns.Span.t,
};
type runtime =
  | Idle
  | Planning
  | Starting
  | Running(running);
type model = {
  latest_request: option(Request.t),
  runtime,
  slice_already_scheduled: bool,
};
let incremental_min_steps: int;
let incremental_min_steps_per_expression: int;
/* Whether the worker reuses the last evaluation for this request. */
let wants_incremental: Request.value => bool;
/* The request without its cache, if the worker would not use that. */
let without_unused_cache: Request.value => Request.value;
/* Whether to send the entries that evaluation has completed since the last
   stream update, given the time spent on it and on sending that one. */
let stream_is_due:
  (~unsent: Core.Time_ns.Span.t, ~last_send: Core.Time_ns.Span.t) => bool;
let predict_reuse_for_request:
  ((key, Request.value)) =>
  (key, Language.IncrEval.t(Language.EvaluatorState.t));
let run_scheduled_slice:
  (
    ~post: ServerMessage.t => unit=?,
    ~step_budget: int=?,
    ~step_limit: int=?,
    model
  ) =>
  model;
let install_message_handler: unit => unit;
