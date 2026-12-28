[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type entry = {
  kind: ProjectorCore.Kind.t,
  model: string,
  test_drawer: bool,
};
module Map: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = Util.Id.Map.t(entry);
};
module RefractorList: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t = list((Util.Id.t, entry));
};
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type multi_state = {
  ids: Util.Id.Map.t(unit),
  suppressed: Util.Id.Map.t(unit),
  ephemerals: Map.t,
};
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  manuals: RefractorList.t,
  multis: multi_state,
  sample_focus: Language.Sample.Focus.t,
  autoprobe_target: list(Util.Id.t),
  pending_probe_cursor: option(list(Util.Id.t)),
  stepping: option(Language.Sample.span_ref),
  tail_target: option(Util.Id.t),
  proofs: Map.t,
  drawer_rows: Util.Id.Map.t(int),
};
let init: t;
let kind_at: (Id.t, t) => option(ProjectorCore.Kind.t);
let chooses_focus: (Id.t, t) => bool;
let focus_probe_ids: t => list(Id.t);
let for_serialization: t => t;
let mk_entry:
  (~model: string=?, ~test_drawer: bool=?, ProjectorCore.Kind.t) => entry;
let to_projector: (Base.piece, Util.Id.t, entry) => Base.projector;
