/* What a splice's sub-editor draws from: the splice's content, measured in
   its own frame, and the projectors that frame draws. */
type splice = {
  segment: Segment.t,
  measured: Measured.t,
  projector_list: list(Id.t),
};
type t = {
  old: bool,
  segment: Segment.t,
  measured: Measured.t,
  splices: Id.Map.t(splice),
  splice_frames: Id.Map.t(Id.t),
  splice_layout: Id.Map.t((Id.t, int)),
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
  missing_shards: list(Tile.t),
  shape_info_map: Language.Statics.Map.t,
  shape_dyn_map: Language.Dynamics.Map.t,
  shape_elaborated: option(Language.Exp.t),
  shape_show_implicit_quantifiers: bool,
};
let sexp_of_t: t => Sexplib.Sexp.t;
let t_of_sexp: Sexplib.Sexp.t => t;
let yojson_of_t: t => Yojson.Safe.t;
let t_of_yojson: Yojson.Safe.t => t;
/* A refractor's syntax as its renderers see it, in the storage wrapper that
   Refractors.to_projector removes. */
let refractor_syntax_piece: (Id.t, TermData.t) => Base.piece;
let mk:
  (
    ~show_implicit_quantifiers: bool,
    ~info_map: Language.Statics.Map.t,
    ~dyn_map: Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t)=?,
    Zipper.t
  ) =>
  t;
let init: Zipper.t => t;
let mark_old: t => t;
let elaborated_phys_eq:
  (option(Language.Exp.t), option(Language.Exp.t)) => bool;
let calculate:
  (
    ~show_implicit_quantifiers: bool,
    Zipper.t,
    Language.Statics.Map.t,
    Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t)=?,
    t
  ) =>
  t;
let splice_opt: (Id.t, t) => option(splice);
/* The innermost splice whose content holds an id, and its cache entry. */
let splice_containing_id: (Id.t, t) => option((Id.t, splice));
/* Whether a frame (None, the root editor; Some(sid), a splice's sub-editor)
   is the one that places an id on screen. */
let frame_owns_id: (option(Id.t), Id.t, t) => bool;
/* The row of the document on which a splice's content begins. */
let doc_row_of_splice: (Id.t, t) => option(int);
