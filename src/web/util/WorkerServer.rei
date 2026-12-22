module Js = Js_of_ocaml.Js;
[@deriving (show, sexp, yojson)]
type key = string;
module Request: {
  /* the incremental cache lives in the worker, per batch key. a stale or
     missing one is safe (reuse_check re-verifies every entry), just a
     colder eval */
  [@deriving (show, sexp, yojson)]
  type prev_source =
    | UseResident;
  /* what to stream during this evaluation. only the pending-eval
     highlight reads effect-free completed entries, so with it off
     [Effects] ships just the effect-bearing ones (completed or in
     flight); the completion response is unaffected */
  [@deriving (show, sexp, yojson)]
  type stream_interest =
    | Full
    | Effects;
  /* a cell's evaluation as the main thread queues it: its program in
     pieces (EvalPieces), each posted once */
  [@deriving (show, sexp, yojson)]
  type value = {
    program: EvalPieces.program,
    prev: prev_source,
    stream: stream_interest,
  };
  [@deriving (show, sexp, yojson)]
  type batch = list((key, value));
  [@deriving (show, sexp, yojson)]
  type t = {
    request_id: int,
    batch,
  };
};

/* a request as posted: every program's layout (each piece's key and
   hash), and the pieces the worker doesn't hold */
module Posted: {
  [@deriving (show, sexp, yojson)]
  type value = {
    layout: EvalPieces.layout,
    prev: Request.prev_source,
    stream: Request.stream_interest,
  };
  [@deriving (show, sexp, yojson)]
  type t = {
    request_id: int,
    batch: list((key, value)),
    pieces: list((EvalPieces.hash, string)),
  };
};

/* a request as the worker evaluates it: its programs composed */
module Evaluation: {
  [@deriving (show, sexp, yojson)]
  type value = {
    expr: Language.Exp.t,
    eval_info_map: Language.EvalInfo.t,
    prev: Request.prev_source,
    stream: Request.stream_interest,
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
    | Evaluate(Posted.t);
};

module ServerMessage: {
  /* Reuse-pass predictions sent before evaluation slices begin. */
  [@deriving (show, sexp, yojson)]
  type reuse_predictions =
    list((key, Language.IncrEval.t(Language.EvaluatorState.t)));

  /* Cache entries completed so far for one batch item. */
  [@deriving (show, sexp, yojson)]
  type stream_update = Language.IncrEval.outbox(Language.EvaluatorState.t);

  /* Instant liveness ping — must not do ReusePass or other batch work. */
  [@deriving (show, sexp, yojson)]
  type ack = {request_id: int};

  /* Predicted reusable cache entries for initializing streamed state. */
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
    /* Time the worker spent inside the evaluator for this batch, so the
     * Evaluation panel can separate evaluation from the queue + result
     * serialization + transfer that the client's round trip also covers.
     * A TimeUtil.span rather than a Core one so the derived converters resolve;
     * see TimeUtil. */
    eval_time: Util.TimeUtil.span,
  };

  /* the request named pieces the worker doesn't hold (a restart, a
     message lost or out of order): post it again with all of them */
  [@deriving (show, sexp, yojson)]
  type resend = {request_id: int};

  [@deriving (show, sexp, yojson)]
  type t =
    | Ack(ack)
    | ReusePlan(reuse_plan)
    | Stream(stream)
    | Result(result)
    | Resend(resend)
    /* The worker's coverage counters so far, after each Result; see
     * CoverageHook. */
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

/* The worker's own incremental caches, per batch key. */
let resident: Stdlib.Hashtbl.t(key, Language.EvaluatorState.incr_eval);

/* The main thread's evaluation: cold, with nothing to stream. */
let evaluate_sync:
  (~eval_info: Language.EvalInfo.t, Language.Exp.t) => Response.value;
type evaluation_start =
  | Yielding(Language.Evaluator.yielding_evaluation)
  | CompletedImmediately(Response.value);
type running = {
  request_id: int,
  key,
  remaining: Evaluation.batch,
  completed: Response.t,
  evaluation: Language.Evaluator.yielding_evaluation,
};
type runtime =
  | Idle
  | Planning
  | Starting
  | Running(running);
type model = {
  latest_request: option(Evaluation.t),
  runtime,
  slice_already_scheduled: bool,
};
let incremental_min_statics: int;
let incremental_min_prev_steps: int;
/* The cache an evaluation starts from: the resident one, if the program is
   big enough to gain from it. */
let gated_prev:
  (~key: key, Evaluation.value) => Language.EvaluatorState.incr_eval;
let predict_reuse_for_request:
  ((key, Evaluation.value)) =>
  (key, Language.IncrEval.t(Language.EvaluatorState.t));
/* Entries without the reuse-cache payload, which the main thread never
   reads. */
let slim_entries:
  Language.IncrEval.t(Language.EvaluatorState.t) =>
  Language.IncrEval.t(Language.EvaluatorState.t);

/* The running batch item's interest, and what of a stream update it wants. */
let current_stream_interest: ref(Request.stream_interest);
let entry_has_effects:
  Language.IncrEval.entry(Language.EvaluatorState.t) => bool;
let filter_stream_interest:
  Language.IncrEval.outbox(Language.EvaluatorState.t) =>
  Language.IncrEval.outbox(Language.EvaluatorState.t);

/* The pieces of the last request received, by hash: what the client counts on
   the worker holding. */
let held: Stdlib.Hashtbl.t(EvalPieces.hash, EvalPieces.content);
type received =
  | Composed(Evaluation.t)
  | Missing(list(EvalPieces.key))
  | Malformed(string);
/* A posted request's programs, from the pieces it carries and those held;
   those it lists are held next, whatever it composes to. */
let receive: Posted.t => received;
let install_message_handler: unit => unit;
