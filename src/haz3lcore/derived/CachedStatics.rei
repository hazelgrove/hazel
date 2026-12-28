/* A persistent snapshot of the checked slices hidden while waiting
   for statics. An empty slice marks just its chain anchor. */
module Touched: {
  type t;
  let empty: t;
  let add: (t, Util.Id.t, Segment.t) => t;
  /* Hide only changed pieces inside a surviving item. */
  let change: (t, Segment.t, Segment.t) => t;
  let mem: (t, Util.Id.t) => bool;
};

/* Relations that cannot be recovered from individual inspector records. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type query =
  | Detail
  | Binding
  | Body
  | Definition
  | Projection
  | Sort;
/* A projected expression may already be part of a selected detail. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type projection =
  | InDetail(Util.Id.t)
  | Expression(Language.Exp.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type relations = {
  /* Positive answers already name their sites. Keep the explicit negatives
     too, so silence is never evidence that a requested detail is absent. */
  absent: list((query, Util.Id.t)),
  pending_eval: Language.EvalWorklist.t,
  probe_sites: option(list(Util.Id.t)),
  targets_of: Util.Id.Map.t(list(Util.Id.t)),
  toplevel: Util.Id.Map.t(Util.Id.t),
  params: Util.Id.Map.t(list(Util.Id.t)),
  functions: Util.Id.Map.t(unit),
  unprobeable: Util.Id.Map.t(unit),
  implied: option(((Util.Direction.t, Util.Id.t), Util.Id.t)),
  definition_bodies: Util.Id.Map.t(Util.Id.t),
  sites: Util.Id.Map.t(list(Util.Id.t)),
  bindings: Util.Id.Map.t(Util.Id.t),
  definitions_of: Util.Id.Map.t(Util.Id.t),
  projections: Util.Id.Map.t(projection),
  sorts: Util.Id.Map.t(Language.Sort.t),
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  relations: option(relations),
  definitions: option(Language.Statics.cache),
  term: Language.Exp.t,
  elaborated: Language.Exp.t,
  info_map: Language.Statics.Map.t,
  error_ids: list(Language.Id.t),
  warning_ids: list(Language.Id.t),
  completion: option(MakeTerm.completion_snapshot),
  stitched: bool, /* term includes other editors */
  targets: Language.Sample.targets,
  probe_ids: Util.Id.Map.t(unit),
  probe_all: bool,
  catch_up: option((t, Zipper.t) => t),
  /* The checked program and the program now in the editor. They differ
     only while an edit is waiting for statics. Ids can survive edits. */
  revision: int,
  requested: int,
  touched: option(Touched.t),
  mark_grace: bool,
  check_failed: bool,
};
let fresh_revision: unit => int;
let outdated: t => bool;
let empty: t;
let is_placeholder: Language.Exp.t => bool;
/* Run the deferred check now for the very program that requested it.
   The callback must compute it synchronously in the current context. */
let finish: (t, unit => t) => t;
let up_to_date: (Zipper.t, t) => t;
let compute_targets:
  (
    ~settings: Language.CoreSettings.t,
    ~term: Language.Exp.t,
    ~info_map: Language.Statics.Map.t,
    ~probe_ids: Language.Id.Map.t(unit)
  ) =>
  Language.Sample.targets;
let probe_ids_of_zipper: Zipper.t => Language.Id.Map.t(unit);
let probes_differ: (Zipper.t, t) => bool;
let init_from_term:
  (
    ~settings: Language.CoreSettings.t,
    ~previous: t=?,
    ~is_dynamic_term: bool,
    ~ctx: Language.Ctx.t=?,
    ~ana: Language.Typ.t=?,
    ~probe_ids: Language.Id.Map.t(unit)=?,
    Language.Exp.t
  ) =>
  t;
let with_targets: (~settings: Language.CoreSettings.t, Zipper.t, t) => t;
type cache_entry = {
  settings: Language.CoreSettings.t,
  source: Segment.t,
  probes: Language.Id.Map.t(unit),
  statics: t,
};
let offered: ref(list(cache_entry));
let offer: (~settings: Language.CoreSettings.t, Zipper.t, t) => unit;
let offered_for: (~settings: Language.CoreSettings.t, Zipper.t) => option(t);
let for_zipper:
  (~settings: Language.CoreSettings.t, Zipper.t, t) => option(t);
let init:
  (
    ~settings: Language.CoreSettings.t,
    ~previous: t=?,
    ~is_dynamic_term: bool,
    ~stitch: Language.Exp.t => Language.Exp.t,
    ~root: Language.Sort.t,
    ~ctx: Language.Ctx.t=?,
    ~ana: Language.Typ.t=?,
    Zipper.t
  ) =>
  t;
