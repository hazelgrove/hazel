/* What a run looks for inside an expression of the program: the samples of the
   probe targets there, with what they capture, and the pinned call, if an
   application there is part of it */
[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_targets;
let equal_probe_targets: (probe_targets, probe_targets) => bool;
[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  /* the expression the elaborated program has at the id, so the one evaluated
     there, and the names that it reads or that the probes inside it capture */
  program_term: Exp.t,
  names: list(Var.t),
  probe_targets,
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
/* The eval info of `program`, the program to evaluate, from the info map of
   the statics that elaborated it. The one place that says which term each id
   stands for. An id that is not in `program`, or that two different
   expressions of it share, has no entry. `targets` are the ids to sample, `pinned` a call to look for. */
let of_info_map:
  (
    ~targets: Sample.targets,
    ~pinned: list(Util.Id.t)=?,
    ~program: Exp.t,
    StaticsBase.Map.t
  ) =>
  t;
