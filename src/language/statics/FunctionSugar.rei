include (module type of SugaredLet);
/* Give each written header its binder's information and collect its probes. */
let add_binder_infos:
  (
    ~probe_ids: Id.Map.t(unit),
    ~user_pat: Pat.t,
    SubexpProbeTargets.t,
    StaticsBase.Map.t
  ) =>
  (SubexpProbeTargets.t, StaticsBase.Map.t);
