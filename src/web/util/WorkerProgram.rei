open Language;
open Haz3lcore;

/* Page and worker have a Segment.t. Only the wire can have a delta. */
[@deriving sexp]
type program('a) =
  | Pieces('a, Sort.t)
  | Stitched(Exp.t);

/* A pin requests one call. Stepping additionally needs the environment
   of one probe, including function values, even when a call is pinned. */
[@deriving sexp]
type focus =
  | Unfocused
  | Pinned(list(Id.t))
  | Stepping(Id.t, option(list(Id.t)));
[@deriving sexp]
type input('a) = {
  question: option(PageReply.question),
  program: program('a),
  settings: CoreSettings.t,
  ana: option(Typ.t),
  probe_ids: Id.Map.t(unit),
  focus,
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

/* An older history entry may have no live evaluation cache. Both
   endpoints can still know a more recent result for sample differences. */
[@deriving sexp]
type base =
  | Resume(int)
  | Samples(int);

[@deriving sexp]
type posted = {
  request_id: int,
  batch: list((string, (input(update), option(base)))),
};

type prepared = {
  expr: Exp.t,
  eval_info_map: EvalInfo.t,
  prev: EvaluatorState.incr_eval,
};
/* Apply the same full capture to the page's cache key and the worker's
   locally reconstructed targets. Only the probe id travels. */
let targets: (option(Id.t), Sample.targets) => Sample.targets;
let focus: (~step_id: Id.t=?, option(list(Id.t))) => focus;
let input:
  (
    ~settings: CoreSettings.t,
    ~ana: option(Typ.t),
    ~step_id: Id.t=?,
    ~pinned: option(list(Id.t)),
    CachedStatics.t
  ) =>
  input(Segment.t);
let same_input: (input(Segment.t), input(Segment.t)) => bool;
let checks_only: input('a) => bool;
let check_program: (~last: CachedStatics.t=?, value) => CachedStatics.t;
let from_check: (value, CachedStatics.t) => prepared;
let prepare: value => prepared;
let of_statics:
  (
    ~prev: EvaluatorState.incr_eval,
    ~targets: Sample.targets,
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
   there is none. After a restart, has_answer also rules out an
   answer already delivered by a previous worker. */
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

/* Reuse captured bindings, arguments and unchanged list elements against
   the same finished run as the evaluator.
   Expand before recording the new result or showing it to any reader. */
[@deriving (show, sexp, yojson)]
type reuse;
let no_reuse: reuse;
let difference: (copies, response) => (response, reuse);
let expand: (copies, reuse, response) => response;
