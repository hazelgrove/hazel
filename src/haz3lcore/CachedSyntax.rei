/* What the shapes and rows were found from. */
type sources =
  ProbeProj.sources(
    (Refractors.RefractorList.t, Refractors.Map.t, option(Id.t)),
  );
/* A proof belongs to its theorem tile. Steps belong to one sample of
   the entire term. A probe on a theorem can have both at once. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type content =
  | Steps(Language.Sample.span_ref)
  | Proofs(list(Id.t));
type drawer('a) = {
  content: 'a,
  minimum: int,
  measured_rows: int,
};
type drawers = {
  steps: option(drawer(Language.Sample.span_ref)),
  proofs: Id.Map.t(drawer(list(Id.t))),
};
type t = {
  drawers,
  old: bool,
  root: Sort.t,
  zipped: (Relatives.t, Selection.t, Segment.t),
  segment: Segment.t,
  measured: Measured.t,
  selection_ids: list(Id.t),
  term_data: TermData.t,
  terms: TermMap.t,
  projector_list: list(Id.t),
  projectors: Id.Map.t(Base.projector),
  shape_map: ProjectorCore.Shape.Map.t,
  refractor_rows: Id.Map.t(int),
  sources,
  shape_show_implicit_quantifiers: bool,
  projector_errors: Id.Map.t(ProjectorBase.error),
  missing_shards: list(Tile.t),
};
let sexp_of_t: t => Sexplib.Sexp.t;
let t_of_sexp: Sexplib.Sexp.t => t;
let yojson_of_t: t => Yojson.Safe.t;
let t_of_yojson: Yojson.Safe.t => t;
/* A refractor's syntax as its renderers see it, in the storage wrapper that
   ProjectorInfo.mk_info removes. */
let refractor_syntax_piece: (Id.t, TermData.t) => Base.piece;
let mk:
  (
    ~root: Sort.t,
    ~show_implicit_quantifiers: bool,
    ~info_map: Language.Statics.Map.t,
    ~dyn_map: Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t)=?,
    Zipper.t
  ) =>
  t;
let init: (~root: Sort.t, Zipper.t) => t;
let semantic_source: (Zipper.t, t) => option(Segment.t);
let mark_old: t => t;
let calculate:
  (
    ~root: Sort.t,
    ~segment: Segment.t=?,
    ~show_implicit_quantifiers: bool,
    Zipper.t,
    Language.Statics.Map.t,
    Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t)=?,
    t
  ) =>
  t;

let refractor_entries: Refractors.t => Refractors.Map.t;
let rows_key: (Id.t, TermData.t) => Id.t;

let live_drawers: (list((content, int)), drawers) => drawers;
let resize: (content, int, drawers) => drawers;
let with_drawers: (Zipper.t, drawers, t) => t;
