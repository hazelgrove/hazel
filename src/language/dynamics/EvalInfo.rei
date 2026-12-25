[@deriving (show({ with_path: false }), sexp, yojson)]
type pin_witness = {
  pinned: list(Util.Id.t),
  present: list(Util.Id.t),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type probing = {
  all: bool,
  own: SubexpProbeTargets.t,
  pin: option(pin_witness),
};
let equal_probing: (probing, probing) => bool;
[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  program_term: Exp.t,
  co_ctx: CoCtx.t,
  probing,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  statics: Util.Id.Map.t(entry),
  targets: Sample.targets,
  /* a call to look for, whose Sample.mk_pinned says that it was made */
  pinned: option(list(Util.Id.t)),
};
let empty: t;
let find_opt: (Util.Id.t, t) => option(entry);
let is_program_node: (Util.Id.t, t) => bool;
let has_statics: t => bool;
let of_targets: Sample.targets => t;
let of_info_map:
  (
    ~probe_all: bool,
    ~targets: Sample.targets,
    ~pinned: option(list(Util.Id.t)),
    StaticsBase.Map.t
  ) =>
  t;
