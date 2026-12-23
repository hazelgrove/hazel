[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  term: Language.Exp.t,
  elaborated: Language.Exp.t,
  info_map: Language.Statics.Map.t,
  error_ids: list(Language.Id.t),
  warning_ids: list(Language.Id.t),
  completion: option(MakeTerm.completion_snapshot),
  /* the probes placed in the program, which statics follows; not those that
     [targets] has besides under probe_all */
  probe_ids: Language.Id.Map.t(unit),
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
   what it affects. [doc] is the editor's handle (CachedSyntax.handle): the
   statics are made from its last ones. */
let init_compositional_term:
  (
    ~settings: Language.CoreSettings.t,
    ~doc: int,
    ~probe_ids: Language.Id.Map.t(unit),
    Language.Exp.t
  ) =>
  t;

/* [init_compositional_term] of a zipper. [shared] is the editor's parse
   cache and [source] the zipper's semantic source as the pieces it parsed. */
let init_compositional:
  (
    ~settings: Language.CoreSettings.t,
    ~doc: int,
    ~stitch: Language.Exp.t => Language.Exp.t,
    ~root: Language.Sort.t,
    ~probe_ids: Language.Id.Map.t(unit)=?,
    ~shared: MakeTerm.Incr.cache=?,
    ~source: Segment.t=?,
    Zipper.t
  ) =>
  t;

/* Per-item statics with the infos that an editor of the zipper shows something
   of (at its caret, its projectors and probes, its problems) brought up to
   date, where the item holding one was reused below an edit it doesn't read. */
let refresh_shown:
  (~projectors: Language.Id.Map.t(Base.projector), Zipper.t, t) => t;
