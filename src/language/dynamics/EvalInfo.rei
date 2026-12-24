[@deriving (show({ with_path: false }), sexp, yojson)]
type pin_witness = {
  pinned: list(Util.Id.t),
  present: list(Util.Id.t),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type probe_targets =
  | ProbeAll(option(pin_witness))
  | ProbeTargets(SubexpProbeTargets.t, option(pin_witness));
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
    ~pinned: list(Util.Id.t)=?,
    StaticsBase.Map.t
  ) =>
  t;
/* Whether an application, on this stack, makes the call to look for. */
let is_pinned: (Util.Id.t, CallStack.t, t) => bool;
