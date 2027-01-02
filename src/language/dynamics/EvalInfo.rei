[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_targets =
  | ProbeAll(SubexpProbeTargets.t)
  | ProbeTargets(SubexpProbeTargets.t);
let equal_probe_targets: (probe_targets, probe_targets) => bool;
[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  program_term: Exp.t,
  co_ctx: CoCtx.t,
  probe_targets,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  statics: Util.Id.Map.t(entry),
  pat_reads: Util.Id.Map.t(CoCtx.uses),
  targets: Sample.targets,
};
let empty: t;
let find_opt: (Util.Id.t, t) => option(entry);
let pat_reads: (Util.Id.t, t) => CoCtx.uses;
let has_statics: t => bool;
let of_targets: Sample.targets => t;
let of_info_map:
  (~probe_all: bool, ~targets: Sample.targets, StaticsBase.Map.t) => t;
