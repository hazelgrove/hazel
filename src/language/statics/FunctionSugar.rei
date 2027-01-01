include (module type of SugaredLet);
/* The id whose binding evaluation actually samples: for a sugared function
   header (`f(x)`, `f@<a>`, `f(x) : T`), its name `f`; otherwise `id`. */
let sample_id: (Id.t, StaticsBase.Map.t) => Id.t;
/* Give each written header its binder's information and collect its probes. */
let add_binder_infos:
  (
    ~probe_ids: Id.Map.t(unit),
    ~user_pat: Pat.t,
    SubexpProbeTargets.t,
    StaticsBase.Map.t
  ) =>
  (SubexpProbeTargets.t, StaticsBase.Map.t);
