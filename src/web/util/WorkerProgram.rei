open Language;
open Haz3lcore;

/* Page and worker have a Segment.t. Only the wire can have a delta. */
[@deriving sexp]
type program('a) =
  | Pieces('a, Sort.t)
  | Stitched(Exp.t);

[@deriving sexp]
type input('a) = {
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
let prepare: value => prepared;
let of_statics:
  (
    ~prev: EvaluatorState.incr_eval,
    ~pinned: option(list(Id.t)),
    CachedStatics.t
  ) =>
  prepared;

type copies;
let empty: copies;
let post: (copies, t) => (copies, posted);
let receive: (copies, posted) => option((copies, t));
let finished:
  (
    copies,
    int,
    list(
      (
        string,
        Util.Result.t((Exp.t, EvaluatorState.t), ProgramResult.error),
      ),
    )
  ) =>
  copies;
