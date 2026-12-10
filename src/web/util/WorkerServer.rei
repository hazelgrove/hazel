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
[@deriving (show({with_path: false}), sexp, yojson, enumerate)]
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
let error_response:
  Core.Exn.t => Core._result('a, Language.ProgramResult.error);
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
let slice_step_budget: int;
let total_step_limit: int;
let initial_model: model;
let incremental_min_statics: int;
let incremental_min_prev_steps: int;
let wants_incremental: Request.value => bool;
let planned_reuse:
  Core.ref(
    list((Language.Exp.t, Language.IncrEval.t(Language.EvaluatorState.t))),
  );
let predict_reuse_for_request:
  ((key, Request.value)) =>
  (key, Language.IncrEval.t(Language.EvaluatorState.t));
let take_planned_reuse:
  Language.Exp.t => option(Language.IncrEval.t(Language.EvaluatorState.t));
let eval_total: Core.ref(Core.Time_ns.Span.t);
let timed_eval: (unit => 'a) => 'a;
let start_evaluation: Request.value => evaluation_start;
let is_latest: (model, Core.Int.t) => bool;
let post_message: ServerMessage.t => unit;
let post_batch_result:
  (model, Core.Int.t, list((string, Response.value))) => unit;
let post_stream_update:
  (
    ~allow_empty: bool=?,
    model,
    Core.Int.t,
    key,
    Language.IncrEval.outbox(Language.EvaluatorState.t)
  ) =>
  unit;
let flush_stream_update:
  (model, Core.Int.t, key, Language.Evaluator.yielding_evaluation) => unit;
let post_ack: Request.t => unit;
let post_reuse_plan: (model, Request.t) => unit;
let schedule_async: ('a => 'b) => unit;
let evaluate_next_batch_item:
  (model, Core.Int.t, Response.t, Request.batch) => model;
let begin_latest_batch: model => model;
let finish_current_item: (model, running, Response.value) => model;
let plan_latest_batch: model => model;
let run_scheduled_slice: model => model;
let install_message_handler: unit => unit;
