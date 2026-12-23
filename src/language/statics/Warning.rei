[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type warning_pat =
  | UnusedVar(string);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type warning_typ =
  | NonContractive(string);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type list_item =
  | Pat(warning_pat)
  | TPat(warning_typ)
  | Typ(warning_typ);
let type_binding: (Ctx.t, TPat.t, Typ.t) => list(list_item);
let rec_type: (Ctx.t, TPat.t, Typ.t) => list(list_item);
let var_is_unused: (CoCtx.t, string) => list(list_item);
let pat_is_unused: (CoCtx.t, Pat.t) => list(list_item);
