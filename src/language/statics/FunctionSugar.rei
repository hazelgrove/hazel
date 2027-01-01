include (module type of SugaredLet);
let enclose: (~user_pat: Pat.t, StaticsBase.Map.t) => StaticsBase.Map.t;
let add_binder_infos:
  (StaticsBase.Map.t, ~user_pat: Pat.t, ~f_name: Pat.t) => StaticsBase.Map.t;
