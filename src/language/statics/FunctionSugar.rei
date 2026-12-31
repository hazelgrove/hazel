include (module type of SugaredLet);
let add_binder_infos:
  (StaticsBase.Map.t, ~user_pat: Pat.t, ~f_name: Pat.t) => StaticsBase.Map.t;
