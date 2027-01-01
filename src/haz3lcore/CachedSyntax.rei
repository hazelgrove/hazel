/* A proof belongs to its theorem tile. Steps belong to one sample of
   the entire term. A probe on a theorem can have both at once. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type content =
  | Steps(Language.Sample.span_ref)
  | Proofs(list(Id.t));
/* An observation belongs to one opening, not just the same term.
   The proof key also lets a resize go straight to its group. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type owner =
  | StepDrawer(Id.t)
  | ProofDrawer(Id.t, Id.t);
type drawer('a) = {
  owner,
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
  segment: Segment.t,
  measured: Measured.t,
  selection_ids: list(Id.t),
  term_data: TermData.t,
  last_expression: option(Id.t),
  terms: TermMap.t,
  semantic_terms: Lazy.t(TermMap.t),
  projector_list: list(Id.t),
  projectors: Id.Map.t(Base.projector),
  shape_map: ProjectorCore.Shape.Map.t,
  refractor_rows: Id.Map.t(int),
  cached_manuals: Refractors.RefractorList.t,
  cached_tail: option(Id.t),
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
   ProjectorInfo.mk_info removes. */
let refractor_syntax_piece: (Id.t, TermData.t) => Base.piece;
let mk:
  (
    ~drawers: drawers=?,
    ~show_implicit_quantifiers: bool,
    ~info_map: Language.Statics.Map.t,
    ~dyn_map: Language.Dynamics.Map.t,
    ~elaborated: option(Language.Exp.t)=?,
    Zipper.t
  ) =>
  t;
let init: Zipper.t => t;
let mark_old: t => t;
let keep_rows: (t, Id.Map.t(int)) => Id.Map.t(int);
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

let rows_key: (Id.t, TermData.t) => Id.t;

let live_drawers:
  (~edited: bool=?, list((content, int)), drawers) => drawers;
let resize: (owner, int, drawers) => drawers;
let with_drawers: (Zipper.t, drawers, t) => t;
