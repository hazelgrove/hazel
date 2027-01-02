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
  /* Names referenced in a pattern's own type annotations or qualifiers
     (InfoPat.typ_co_ctx), for patterns that have any. */
  pat_reads: Util.Id.Map.t(list(Var.t)),
  targets: Sample.targets,
};
let empty: t;
let find_opt: (Util.Id.t, t) => option(entry);
let find_pat_reads: (Util.Id.t, t) => list(Var.t);
let has_statics: t => bool;
let of_targets: Sample.targets => t;
let of_info_map:
  (~probe_all: bool, ~targets: Sample.targets, StaticsBase.Map.t) => t;
