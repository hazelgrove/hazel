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
type request_kind =
  /* adding or focusing a probe: always captures */
  | Explicit
  /* automatic: moves the focus only if the probe would otherwise show ⊖ */
  | Fill_gap;
/* A request to move the sample focus to one of these probes (in lexical
   order; the caret's is tried first) once evaluation gives them samples. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type pending_probe_cursor = {
  ids: list(Util.Id.t),
  kind: request_kind,
};
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  manuals: RefractorList.t,
  multis: multi_state,
  sample_focus: Language.Sample.Focus.t,
  autoprobe_target: list(Util.Id.t),
  pending_probe_cursor: option(pending_probe_cursor),
};
let init: t;
let for_serialization: t => t;
let mk_entry: (~model: string=?, ProjectorCore.Kind.t) => entry;
let to_projector: (Base.piece, Util.Id.t, entry) => Base.projector;
