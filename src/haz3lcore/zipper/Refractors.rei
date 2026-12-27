[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type entry = {
  kind: ProjectorCore.Kind.t,
  model: string,
  /* This probe supplied its target's parentheses. An explicit inner
     pair, as in ^^probe((x + y)), belongs to the argument instead. */
  [@yojson.default false] [@sexp.default false] [@sexp_drop_default.sexp]
  grouped: bool,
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
};
let init: t;
let is_grouped: (Util.Id.t, t) => bool;
let kind_at: (Id.t, t) => option(ProjectorCore.Kind.t);
let chooses_focus: (Id.t, t) => bool;
let focus_probe_ids: t => list(Id.t);
let for_serialization: t => t;
let mk_entry:
  (~grouped: bool=?, ~model: string=?, ProjectorCore.Kind.t) => entry;
let to_projector: (Base.piece, Util.Id.t, entry) => Base.projector;
