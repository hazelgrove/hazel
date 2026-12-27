include (module type of SugaredLet);
/* Give the written header's wrappers the analyzed binder's information. */
let add_binder_infos:
  (StaticsBase.Map.t, ~user_pat: Pat.t, ~binder: Pat.t) => StaticsBase.Map.t;
