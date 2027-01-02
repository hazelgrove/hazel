[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  id: Util.Id.t,
  expected_ty: Typ.t,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type uses = Util.VarMap.t_(list(entry));
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  uses,
  has_hole: bool,
};
let empty: t;
let equal: (t, t) => bool;
let hole: t;
let mk: (Ctx.t, Ctx.t, t) => t;
let union: list(t) => t;
let program_names: (t, t) => t;
let singleton: (string, Util.Id.t, Typ.t) => t;
let meet: (Ctx.t, list(entry)) => Typ.t;
let contains: (t, Var.t) => bool;
let has_any: (t, list(Var.t)) => bool;
let bindings: (Ctx.t, t) => Binding.s;
let of_bindings: Binding.s => t;
