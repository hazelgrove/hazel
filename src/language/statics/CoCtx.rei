[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  id: Util.Id.t,
  expected_ty: Typ.t,
};
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Util.Maps.StringMap.t(list(entry));
let equal: (t, t) => bool;
let empty: t;
let to_list: t => list((string, list(entry)));
let contains: (t, string) => bool;
let filter: (((string, list(entry))) => bool, t) => t;
let uses: (t, string) => list(entry);
let mk: (Ctx.t, Ctx.t, t) => t;
let union: list(t) => t;
let singleton: (string, Util.Id.t, Typ.t) => t;
let meet: (Ctx.t, list(entry)) => Typ.t;
let contains_hole: t => bool;
let has_any: (t, list(Var.t)) => bool;
let of_bindings: Binding.s => t;
