[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type pin_witness = {
  pinned: list(Util.Id.t),
  present: list(Util.Id.t),
};
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type probe_targets = {
  all: bool,
  own: SubexpProbeTargets.t,
  full: list(Util.Id.t),
  pin: option(pin_witness),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  program_term: Exp.t,
  co_ctx: CoCtx.t,
  probe_targets,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  statics: Util.Id.Map.t(entry),
  targets: Sample.targets,
  pinned: option(list(Util.Id.t)),
};
let empty: t;
let find_opt: (Util.Id.t, t) => option(entry);
let has_statics: t => bool;
let of_targets: Sample.targets => t;
let of_info_map:
  (
    ~probe_all: bool,
    ~pinned: option(list(Util.Id.t)),
    ~targets: Sample.targets,
    StaticsBase.Map.t
  ) =>
  t;
