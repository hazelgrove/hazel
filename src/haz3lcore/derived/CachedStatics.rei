[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  term: Language.Exp.t,
  elaborated: Language.Exp.t,
  info_map: Language.Statics.Map.t,
  error_ids: list(Language.Id.t),
  warning_ids: list(Language.Id.t),
  completion: option(MakeTerm.completion_snapshot),
  targets: Language.Sample.targets,
  /* The zipper's own probe pins these statics were computed for. */
  pins: Language.Id.Map.t(unit),
};
let empty: t;
/* Every id automatic probing may put a probe on. */
let all_probeable_ids: Language.Statics.Map.t => Language.Id.Map.t(unit);
let compute_targets:
  (
    ~settings: Language.CoreSettings.t,
    ~info_map: Language.Statics.Map.t,
    ~probe_ids: Language.Id.Map.t(unit)
  ) =>
  Language.Sample.targets;
/* Ids of the projectors that request dynamics (Projector.dynamics). */
let projector_probe_ids:
  Language.Id.Map.t(Base.projector) => Language.Id.Map.t(unit);
/* `projectors` adds the ids of projectors that request dynamics. */
let probe_ids_of_zipper:
  (~projectors: Language.Id.Map.t(Base.projector)=?, Zipper.t) =>
  Language.Id.Map.t(unit);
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
let with_targets:
  (
    ~settings: Language.CoreSettings.t,
    ~projectors: Language.Id.Map.t(Base.projector)=?,
    Zipper.t,
    t
  ) =>
  t;
type cache_entry = {
  settings: Language.CoreSettings.t,
  source: Segment.t,
  probes: Language.Id.Map.t(unit),
  statics: t,
};
/* The most recent results of `init`, newest first. */
let last_inits: ref(list(cache_entry));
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
