module Js = Js_of_ocaml.Js;
[@deriving (show, sexp, yojson)]
type key = string;
module Request: {
  [@deriving (show, sexp, yojson)]
  type value = {
    expr: Language.Exp.t,
    eval_info_map: Language.EvalInfo.t,
    prev: Language.EvaluatorState.incr_eval,
    foreign: list((string, Language.Exp.t)),
    /* No pending source edits or reused entries to decorate. */
    store_refresh: bool,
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
  type stream_update = Language.IncrEval.outbox(Language.EvaluatorState.t);
  [@deriving (show, sexp, yojson)]
  type ack = {request_id: int};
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
module Active: {
  type request;
  type response;
  type reports;
  let reports: unit => reports;
  type program;
  let program: Request.t => option(program);
  let encode_request: (~previous: program=?, ClientMessage.t) => request;
  let decode_request: (~previous: program=?, request) => ClientMessage.t;
  let size_request: request => Core.Byte_units.t;
  let encode_response: (~reports: reports=?, ServerMessage.t) => response;
  let decode_response: (~reports: reports=?, response) => ServerMessage.t;
  let size_response: response => Core.Byte_units.t;
};
let evaluate_sync: Request.value => Response.value;
type evaluation_start =
  | Yielding(Language.Evaluator.yielding_evaluation)
  | CompletedImmediately(Response.value);
let result_state:
  (~store_refresh: bool, Language.EvaluatorState.t) =>
  Language.EvaluatorState.t;
let progress_for:
  (Request.value, ServerMessage.stream_update) => ServerMessage.stream_update;
type running = {
  request_id: int,
  key,
  remaining: Request.batch,
  completed: Response.t,
  evaluation: Language.Evaluator.yielding_evaluation,
  progress: ServerMessage.stream_update => ServerMessage.stream_update,
  store_refresh: bool,
  reads_at_start: int,
  last_progress: Core.Time_ns.t,
};
type runtime =
  | Idle
  | Starting
  | Running(running);
type model = {
  latest_request: option(Request.t),
  refresh_cache: Language.EvaluatorState.incr_eval,
  runtime,
  slice_already_scheduled: bool,
};
let incremental_min_statics: int;
let incremental_min_prev_steps: int;
let start_evaluation: Request.value => evaluation_start;
let install_message_handler: unit => unit;
