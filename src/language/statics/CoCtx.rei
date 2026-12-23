[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  id: Util.Id.t,
  expected_ty: Typ.t,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t;
let empty: t;
let is_empty: t => bool;
/* by name, in order; each name's uses are in the program's */
let to_list: t => list((Var.t, list(entry)));
let lookup: (t, Var.t) => option(list(entry));
let contains: (t, Var.t) => bool;
let names: t => list(Var.t);
let filter_names: (Var.t => bool, t) => t;
let filter_uses: (entry => bool, t) => t;
/* without those of these names: a few of many */
let without: (list(Var.t), t) => t;
let mk: (Ctx.t, Ctx.t, t) => t;
/* Of two, it costs what the one with fewer names has. */
let union: list(t) => t;
let singleton: (string, Util.Id.t, Typ.t) => t;
let meet: (Ctx.t, list(entry)) => Typ.t;
let contains_hole: t => bool;
let has_any: (t, list(Var.t)) => bool;
let of_bindings: Binding.s => t;
