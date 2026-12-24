module Js = Js_of_ocaml.Js;
[@deriving (show, sexp, yojson)]
type key = string;
module Request: {
  [@deriving (show, sexp, yojson)]
  type value = {
    expr: Language.Exp.t,
    eval_info_map: Language.EvalInfo.t,
    prev: Language.EvaluatorState.incr_eval,
    use_held_prev: bool,
    foreign: list((string, Language.Exp.t)),
    foreign_version: int,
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
    | Evaluate(Request.t)
    | EvaluateShared(bool, Request.t)
    | ResetResponses;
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
    final_streams: list(stream),
  };
  [@deriving (show, sexp, yojson)]
  type t =
    | Ack(ack)
    | Resend(ack)
    | ReusePlan(reuse_plan)
    | Stream(stream)
    | Result(result)
    | Shared(bool, t)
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
module Held: {
  let max_keys: int;
  let clear: unit => unit;
  let resolve: (key, Request.value) => Request.value;
  let keep: (key, Response.value) => Response.value;
};
type evaluation_start =
  | Yielding(Language.Evaluator.yielding_evaluation)
  | CompletedImmediately(Response.value);
type running = {
  request_id: int,
  key,
  remaining: Request.batch,
  completed: Response.t,
  evaluation: Language.Evaluator.yielding_evaluation,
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
let incremental_min_statics: int;
let incremental_min_prev_steps: int;
let predict_reuse_for_request:
  ((key, Request.value)) =>
  (key, Language.IncrEval.t(Language.EvaluatorState.t));
let response_reset: ref(bool);
let share_response: ServerMessage.t => ServerMessage.t;
let install_message_handler: unit => unit;
