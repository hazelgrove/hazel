open Util;
/* The page names pieces. Only the worker knows which other sites those
   names lead to. No source segment or editor crosses in this question. */
[@deriving sexp]
type question = {
  check_only: bool,
  show_incremental_deco: bool,
  previous: option(int),
  probe_sites: option(list(Id.t)),
  ancestor: option(Id.t),
  slot: option((Id.t, int)),
  indicated: option(Id.t),
  nearby: list(Id.t),
  projections: list(Id.t),
};
let question: (~source: Segment.t=?, Editor.t) => question;
let display: question;

/* A selected answer may travel in full, or as changes against the
   response the page named in the question. Expand before receiving.
   Both endpoints keep response numbers from WorkerClient. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t;
let answer: (question, CachedStatics.t) => t;
let difference: ((int, t), t) => t;
let expand: (option((int, t)), t) => option(t);
let receive: (~request_id: int, t, CachedStatics.t) => CachedStatics.t;

type policy =
  | Hide
  | Keep
  | Unchanged;
let waiting:
  (
    ~policy: policy=?,
    ~previous: Segment.t=?,
    ~root: Language.Sort.t,
    ~source: Segment.t,
    ~request_id: int,
    CachedStatics.t
  ) =>
  CachedStatics.t;
let decorations: CachedStatics.t => PageStatics.t;
