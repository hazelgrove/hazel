/* The probe targets inside an expression of the program, and what the samples
   there capture */
[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_targets;
let equal_probe_targets: (probe_targets, probe_targets) => bool;
[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  /* the expression the elaborated program has at the id, so the one evaluated
     there, the names it reads, and any names explicit probes inside it capture */
  program_term: Exp.t,
  free_vars: list(Var.t),
  probe_vars: list(Var.t),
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
let of_targets: Sample.targets => t;
/* The eval info of `program`, the program to evaluate, from the info map of
   the statics that elaborated it. The one place that says which term each id
   stands for. An id that is not in `program`, or that two different
   expressions of it share, has no entry. `targets` are the ids to sample. */
let of_info_map:
  (~targets: Sample.targets, ~program: Exp.t, StaticsBase.Map.t) => t;
