[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  id: Util.Id.t,
  expected_ty: Typ.t,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Util.VarMap.t_(list(entry));
let empty: t;
let to_list: t => list((Var.t, list(entry)));
let lookup: (t, Var.t) => option(list(entry));
let names: t => list(Var.t);
let filter_names: (Var.t => bool, t) => t;
let mk: (Ctx.t, Ctx.t, t) => t;
let union: list(t) => t;
let singleton: (string, Util.Id.t, Typ.t) => t;
let meet: (Ctx.t, list(entry)) => Typ.t;
let contains_hole: t => bool;
let has_any: (t, list(Var.t)) => bool;
let of_bindings: Binding.s => t;
