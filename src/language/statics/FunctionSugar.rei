let detect: Pat.t => option((Pat.t, list(Pat.t), option(Typ.t)));
let rewrite:
  (
    ~orig_let: Exp.t,
    ~f_name: Pat.t,
    ~args: list(Pat.t),
    ~ret_ty: option(Typ.t),
    ~def: Exp.t,
    ~body: Exp.t
  ) =>
  Exp.t;
let add_binder_infos:
  (StaticsBase.Map.t, ~user_pat: Pat.t, ~f_name: Pat.t) => StaticsBase.Map.t;
let binder: Pat.t => Pat.t;
let map_binder: (Pat.t => Pat.t, Pat.t) => Pat.t;
