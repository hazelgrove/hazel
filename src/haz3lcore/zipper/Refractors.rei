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
  | Fill_gap
  /* unpinning: moves the focus only if its call has no sample */
  | If_lost;
/* A request to move the sample focus to the first of these probes that
   evaluation gives samples. */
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
  /* A program's result and the exact sample being stepped are local to a cell. */
  tail_target: option(Util.Id.t),
  stepping: option(Language.Sample.span_ref),
  /* That anchor is the whole program's, which Auto Probe's All mode takes. */
  [@sexp.bool]
  autoprobe_all: bool,
  pending_probe_cursor: option(pending_probe_cursor),
  /* The last action edited the program, and has not yet requested the focus
     for the line it edited. */
  [@sexp.bool]
  line_edited: bool,
};
let init: t;
let entry_at: (Id.t, t) => option(entry);
let kind_at: (Id.t, t) => option(ProjectorCore.Kind.t);
let chooses_focus: (Id.t, t) => bool;
let focus_probe_ids: t => list(Id.t);
let for_serialization: t => t;
let mk_entry: (~model: string=?, ProjectorCore.Kind.t) => entry;
let to_projector: (Base.piece, Util.Id.t, entry) => Base.projector;
