[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  term: Language.Exp.t,
  elaborated: Language.Exp.t,
  info_map: Language.Statics.Map.t,
  error_ids: list(Language.Id.t),
  warning_ids: list(Language.Id.t),
  completion: option(MakeTerm.completion_snapshot),
  targets: Language.Sample.targets,
};
let empty: t;
let compute_targets:
  (
    ~settings: Language.CoreSettings.t,
    ~info_map: Language.Statics.Map.t,
    ~probe_ids: Language.Id.Map.t(unit)
  ) =>
  Language.Sample.targets;
let probe_ids_of_zipper: Zipper.t => Language.Id.Map.t(unit);
let init_from_term:
  (
    ~settings: Language.CoreSettings.t,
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
    ~is_dynamic_term: bool,
    ~stitch: Language.Exp.t => Language.Exp.t,
    ~root: Language.Sort.t,
    ~ctx: Language.Ctx.t=?,
    ~ana: Language.Typ.t=?,
    Zipper.t
  ) =>
  t;

/* Per-item statics of a whole program (DefStatics): an edit re-analyzes only
   what it affects. */
let init_compositional_term:
  (
    ~settings: Language.CoreSettings.t,
    ~probe_ids: Language.Id.Map.t(unit),
    Language.Exp.t
  ) =>
  t;

/* Statics of a term from its DefStatics run; [elaborated] stands in for the
   grafted elaboration. */
let of_def_statics:
  (
    ~settings: Language.CoreSettings.t,
    ~probe_ids: Language.Id.Map.t(unit),
    ~elaborated: Language.Exp.t=?,
    Language.Exp.t,
    DefStatics.t
  ) =>
  t;

/* [init_compositional_term] of a zipper. [shared] is the editor's parse
   cache and [source] the zipper's semantic source as the pieces it parsed. */
let init_compositional:
  (
    ~settings: Language.CoreSettings.t,
    ~stitch: Language.Exp.t => Language.Exp.t,
    ~root: Language.Sort.t,
    ~probe_ids: Language.Id.Map.t(unit)=?,
    ~shared: MakeTerm.Incr.cache=?,
    ~source: Segment.t=?,
    Zipper.t
  ) =>
  t;

/* Per-item statics read afresh at [at] where the item holding it was reused
   in a stale ctx, so the names in scope there are seen. */
let refresh_compositional:
  (~settings: Language.CoreSettings.t, ~at: Language.Id.t, t) => t;
