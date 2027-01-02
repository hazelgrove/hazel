[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  term: Language.Exp.t,
  elaborated: Language.Exp.t,
  info_map: Language.Statics.Map.t,
  error_ids: list(Language.Id.t),
  warning_ids: list(Language.Id.t),
  completion: option(MakeTerm.completion_snapshot),
  targets: Language.Sample.targets,
  probe_ids: Util.Id.Map.t(unit),
  probe_all: bool,
  catch_up: option(Zipper.t => t),
};
let empty: t;
/* In place of the statics of a program that is nested too deeply for the
   stack: it knows no types and no errors, and is told by is_too_deep. */
let too_deep: t;
let is_too_deep: t => bool;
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
/* Walks are transient. A frame can keep a walk only for an editor
   it calculated with the same identity, even across deferred edits. */
module Walks: {
  let eligible:
    (
      ~settings: Language.CoreSettings.t,
      ~is_dynamic_term: bool,
      ~ctx: option(Language.Ctx.t),
      ~ana: option(Language.Typ.t)
    ) =>
    bool;
  let reset: unit => unit;
  let during: (~key: string, unit => 'a) => 'a;
  let keep: (~root: Language.Sort.t, t) => unit;
  let forget: t => unit;
  let previous: (~root: Language.Sort.t, t) => option(Language.Statics.cache);
};
let init_from_term:
  (
    ~previous: t=?,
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
    ~previous: t=?,
    ~settings: Language.CoreSettings.t,
    ~is_dynamic_term: bool,
    ~stitch: Language.Exp.t => Language.Exp.t,
    ~root: Language.Sort.t,
    ~ctx: Language.Ctx.t=?,
    ~ana: Language.Typ.t=?,
    Zipper.t
  ) =>
  t;
