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
  cached_tail: option(Id.t),
  cached_stepping: option(Language.Sample.span_ref),
  cached_drawer_rows: Id.Map.t(int),
  cached_drawer_width: int,
  cached_proofs: Refractors.Map.t,
  projector_errors: Id.Map.t(ProjectorBase.error),
  missing_shards: list(Tile.t),
  shape_info_map: Language.Statics.Map.t,
  shape_dyn_map: Language.Dynamics.Map.t,
  shape_elaborated: option(Language.Exp.t),
};
let sexp_of_t: t => Sexplib.Sexp.t;
let t_of_sexp: Sexplib.Sexp.t => t;
let yojson_of_t: t => Yojson.Safe.t;
let t_of_yojson: Yojson.Safe.t => t;
let mk:
  (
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
    Zipper.t,
    Language.Statics.Map.t,
    Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t)=?,
    t
  ) =>
  t;
/* The id a probe's drawer rows are keyed by: its term's last top-level tile. */
let rows_key: (Id.t, TermData.t) => Id.t;
/* Every refractor by id: an ephemeral entry over a manual one, either over a
   proof. */
let refractor_entries: Refractors.t => Refractors.Map.t;
let mk_refractor_rows:
  (
    Zipper.t,
    TermData.t,
    Language.Statics.Map.t,
    Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t)
  ) =>
  Id.Map.t(int);
