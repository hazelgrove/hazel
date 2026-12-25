[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_targets =
  | ProbeAll
  | ProbeTargets(SubexpProbeTargets.t);
let equal_probe_targets: (probe_targets, probe_targets) => bool;
[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  elab_term: Exp.t,
  co_ctx: CoCtx.t,
  probe_targets,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  statics: Util.Id.Map.t(entry),
  targets: Sample.targets,
};
let empty: t;
let find_opt: (Util.Id.t, t) => option(entry);
let is_program_node: (Util.Id.t, t) => bool;
let has_statics: t => bool;
let is_cast_of: (Util.Id.t, Exp.t) => bool;
let of_targets: Sample.targets => t;
let of_info_map:
  (~probe_all: bool, ~targets: Sample.targets, StaticsBase.Map.t) => t;
