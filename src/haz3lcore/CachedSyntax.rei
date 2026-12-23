type t = {
  old: bool,
  segment: Segment.t,
  measured: Measured.t,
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
  /* incremental measure/parse memos; each editor keeps its own */
  m_cache: Measured.Incr.cache,
  t_cache: MakeTerm.Incr.cache,
  /* the zipper relatives and selection [segment] was zipped from, with
     [segment] itself: an update replacing [segment] voids the pair */
  zipped: (Relatives.t, Selection.t, Segment.t),
};
let sexp_of_t: t => Sexplib.Sexp.t;
let t_of_sexp: Sexplib.Sexp.t => t;
let yojson_of_t: t => Yojson.Safe.t;
let t_of_yojson: Yojson.Safe.t => t;
/* A refractor's syntax as its renderers see it, in the storage wrapper that
   ProjectorInfo.mk_info removes. */
let refractor_syntax_piece: (Id.t, TermData.t) => Base.piece;
/* [segment]: the zipper's zip, when the caller has it */
let mk:
  (
    ~root: Sort.t,
    ~m_cache: Measured.Incr.cache=?,
    ~t_cache: MakeTerm.Incr.cache=?,
    ~segment: Segment.t=?,
    ~info_map: Language.Statics.Map.t,
    ~dyn_map: Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t)=?,
    Zipper.t
  ) =>
  t;
let init:
  (
    ~root: Sort.t,
    ~m_cache: Measured.Incr.cache=?,
    ~t_cache: MakeTerm.Incr.cache=?,
    Zipper.t
  ) =>
  t;
let mark_old: t => t;
/* a number the editor has for as long as it lives, and no other has */
let handle: t => int;
/* the syntax with [from]'s incremental caches */
let with_caches_of: (~from: t, t) => t;
/* the zipper's program as semantics reads it, when this syntax's segment
   was zipped from it; None under an unparsed buffer */
let semantic_source: (Zipper.t, t) => option(Segment.t);
let elaborated_phys_eq:
  (option(Language.Exp.t), option(Language.Exp.t)) => bool;
let calculate:
  (
    ~root: Sort.t,
    ~segment: Segment.t=?,
    Zipper.t,
    Language.Statics.Map.t,
    Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t)=?,
    t
  ) =>
  t;
