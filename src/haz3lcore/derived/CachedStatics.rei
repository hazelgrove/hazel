/* A persistent snapshot of the checked slices hidden while waiting
   for statics. An empty slice marks just its chain anchor. */
module Touched: {
  type t;
  let empty: t;
  let add: (t, Util.Id.t, Segment.t) => t;
  let mem: (t, Util.Id.t) => bool;
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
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
