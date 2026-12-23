type splice = {
  segment: Segment.t,
  measured: Measured.t,
  projector_list: list(Id.t),
};
type t = {
  old: bool,
  main_splice: splice,
  splices: Id.Map.t(splice),
  selection_ids: list(Id.t),
  term_data: TermData.t,
  terms: TermMap.t,
  projector_list: list(Id.t),
  projectors: Id.Map.t(Base.projector),
  shape_map: ProjectorCore.Shape.Map.t,
  refractor_rows: Id.Map.t(int),
  cached_manuals: Refractors.RefractorList.t,
  cached_ephemerals: Refractors.Map.t,
  projector_errors: Id.Map.t(ProjectorBase.error),
  splice_layout: Id.Map.t((Id.t, int)),
  missing_shards: list(Tile.t),
  shape_info_map: Language.Statics.Map.t,
  shape_dyn_map: Language.Dynamics.Map.t,
  shape_elaborated: option(Language.Exp.t),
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
    ~info_map: Language.Statics.Map.t,
    ~dyn_map: Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t)=?,
    Zipper.t
  ) =>
  t;
let splice_projector_list: Segment.t => list(Id.t);
let mk_splice_map: (Segment.t, ProjectorCore.Shape.Map.t) => Id.Map.t(splice);
let init: Zipper.t => t;
let mark_old: t => t;
let elaborated_phys_eq:
  (option(Language.Exp.t), option(Language.Exp.t)) => bool;
let calculate:
  (
    Zipper.t,
    Language.Statics.Map.t,
    Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t)=?,
    t
  ) =>
  t;
let measured: t => Measured.t;
let segment: t => Segment.t;
let splice_opt: (Id.t, t) => option(splice);
let splice_containing_id: (Id.t, t) => option((Id.t, splice));
let frame_owns_id: (option(Id.t), Id.t, t) => bool;
let doc_row_of_splice: (Id.t, t) => option(int);
