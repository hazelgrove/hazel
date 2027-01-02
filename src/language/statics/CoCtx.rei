[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  id: Util.Id.t,
  expected_ty: Typ.t,
  /* The outermost dot of a direct selection at this use, within
     the expression whose co-context this is. */
  selected_by: option(Util.Id.t),
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type uses = Util.VarMap.t_(list(entry));
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  uses,
  has_hole: bool,
};
let empty: t;
let hole: t;
let mk: (Ctx.t, Ctx.t, t) => t;
let union: list(t) => t;
let program_names: (t, t) => t;
let singleton: (string, Util.Id.t, Typ.t) => t;
let select: (~receiver: Exp.t, ~dot: Util.Id.t, t) => t;
let meet: (Ctx.t, list(entry)) => Typ.t;
let contains: (t, Var.t) => bool;
let has_any: (t, list(Var.t)) => bool;
let bindings: (Ctx.t, t) => Binding.s;
let of_bindings: Binding.s => t;
