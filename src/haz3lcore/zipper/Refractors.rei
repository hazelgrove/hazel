[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type entry = {
  kind: ProjectorCore.Kind.t,
  model: string,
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
  /* A program's result and the exact sample being stepped are local to a cell. */
  [@default None]
  tail_target: option(Util.Id.t),
  [@default None]
  stepping: option(Language.Sample.span_ref),
  pending_probe_cursor: option(list(Util.Id.t)),
};
let init: t;
let entry_at: (Id.t, t) => option(entry);
/* Entries used to size and draw the probes. */
let entries: t => Map.t;
let kind_at: (Id.t, t) => option(ProjectorCore.Kind.t);
let chooses_focus: (Id.t, t) => bool;
let focus_probe_ids: t => list(Id.t);
let for_serialization: t => t;
let for_copy: (Util.Id.Map.t(Util.Id.t), t) => t;
let mk_entry: (~model: string=?, ProjectorCore.Kind.t) => entry;
let to_projector: (Base.piece, Util.Id.t, entry) => Base.projector;
