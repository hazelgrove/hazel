open Util;

/* The page names pieces. Only the worker knows which other sites those
   names lead to. No source segment or editor crosses in this question. */
[@deriving sexp]
type question = {
  check_only: bool,
  previous: option(int),
  ancestor: option(Id.t),
  adjacent: list(Id.t),
  indicated: option(Id.t),
  nearby: list(Id.t),
  projections: list(Id.t),
};

let question: Editor.Model.t => question;
let display: question;

/* A selected answer may travel in full, or as changes against the
   response the page named in the question. Expand before reading. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t;

type unpacked = {
  info_map: Language.Statics.Map.t,
  theorem_ctxs: Id.Map.t(Language.Ctx.t),
  errors: list(Id.t),
  warnings: list(Id.t),
  sites: Id.Map.t(list(Id.t)),
  bindings: Id.Map.t(Id.t),
  projections: Id.Map.t(Language.Exp.t),
};

let answer: (~base: t=?, question, CachedStatics.t) => t;
let difference: ((int, t), t) => t;
let expand: (option((int, t)), t) => option(t);
let unpack: t => unpacked;
