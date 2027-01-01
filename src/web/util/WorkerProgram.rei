open Language;
open Haz3lcore;

/* Page and worker have a Segment.t. Only the wire can have a delta. */
[@deriving sexp]
type program('a) =
  | Pieces('a, Sort.t)
  | Stitched(Exp.t);

[@deriving sexp]
type input('a) = {
  question: option(PageReply.question),
  program: program('a),
  settings: CoreSettings.t,
  ana: option(Typ.t),
  probe_ids: Id.Map.t(unit),
  pinned: option(list(Id.t)),
};

type value = {
  previous: option(Segment.t),
  /* local parse hint */ input: input(Segment.t),
  prev: EvaluatorState.incr_eval,
};
/* A batch is either one slide with a question or any number of ordinary
   cells without questions. post rejects a mixed batch before transmission. */
type batch = list((string, value));
type t = {
  request_id: int,
  batch,
};

[@deriving sexp]
type update =
  | Load(Segment.t)
  | Change(int, EditIdentity.edit);

[@deriving sexp]
type posted = {
  request_id: int,
  batch: list((string, (input(update), option(int)))),
};

type prepared = {
  expr: Exp.t,
  eval_info_map: EvalInfo.t,
  prev: EvaluatorState.incr_eval,
};
let input:
  (
    ~settings: CoreSettings.t,
    ~ana: option(Typ.t),
    ~pinned: option(list(Id.t)),
    CachedStatics.t
  ) =>
  input(Segment.t);
let same_input: (input(Segment.t), input(Segment.t)) => bool;
let checks_only: input('a) => bool;
let check_program: (~last: CachedStatics.t=?, value) => CachedStatics.t;
let prepare: value => prepared;
let of_statics:
  (
    ~prev: EvaluatorState.incr_eval,
    ~pinned: option(list(Id.t)),
    CachedStatics.t
  ) =>
  prepared;

/* What one side remembers of the other: per cell the last source, with the
   request that brought it, and the caches of finished evaluations. The page
   and the worker each hold one, and keep them in step by the functions below. */
type copies;
let empty: copies;
/* The page's step: each source as an edit of the last one posted, or whole if
   there is none. A patch also needs a check shared with this worker. */
let post: (~has_answer: int => bool=?, copies, t) => (copies, posted);
/* The worker's step. None if an edit was made against a source that this side
   does not have: nothing is taken then, and the page is to post in full. */
let receive: (copies, posted) => option((copies, t));
/* The step of both sides when the request with this number has its results. */
type response =
  list(
    (string, Util.Result.t((Exp.t, EvaluatorState.t), ProgramResult.error)),
  );
let finished: (copies, int, response) => copies;

/* Reuse equal captures against the same finished run as the evaluator.
   Expand before recording the new result or showing it to any reader. */
[@deriving (show, sexp, yojson)]
type reuse;
let no_reuse: reuse;
let difference: (copies, response) => (response, reuse);
let expand: (copies, reuse, response) => response;
