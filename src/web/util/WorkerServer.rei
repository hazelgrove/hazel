module Js = Js_of_ocaml.Js;
[@deriving (show, sexp, yojson)]
type key = string;
module Request = WorkerProgram;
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
  [@deriving sexp]
  type t =
    | Evaluate(Request.posted)
    | Cancel({
        request_id: int,
        keep: bool,
      });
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
    value_answer: option(Haz3lcore.PageReply.t),
    request_id: int,
    response: Response.t,
    reuse: Request.reuse,
    eval_time: Util.TimeUtil.span,
  };
  [@deriving (show, sexp, yojson)]
  type t =
    | NeedFull(ack)
    | Ack(ack)
    | Checking(int, key)
    | Checked({
        key: string,
        request_id: int,
        reply: option(Haz3lcore.PageReply.t),
      })
    | Stream(stream)
    | Result(result)
    | Coverage(string);
};
[@deriving (show({ with_path: false }), sexp, yojson, enumerate, eq)]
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
let evaluate_sync: Request.prepared => Response.value;
type evaluation_start =
  | Yielding(Language.Evaluator.yielding_evaluation)
  | CompletedImmediately(Response.value);
let incremental_min_statics: int;
let incremental_min_prev_steps: int;
let start_evaluation: Request.value => evaluation_start;
let install_message_handler:
  (~step_limit: int=?, ~on_walk: Language.Statics.cache => unit=?, unit) =>
  unit;
