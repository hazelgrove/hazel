[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type warning_pat =
  | UnusedVar(string);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type warning_typ =
  | NonContractive(string);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type together =
  | Branches
  | Elements;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type warning_exp =
  | TwoNames(together, Naming.two_names);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type list_item =
  | Exp(warning_exp)
  | Pat(warning_pat)
  | TPat(warning_typ)
  | Typ(warning_typ);
let type_binding: (Ctx.t, TPat.t, Typ.t) => list(list_item);
let rec_type: (Ctx.t, TPat.t, Typ.t) => list(list_item);
let var_is_unused: (CoCtx.t, string) => list(list_item);

/* TRIAL: see Warning.re. */
let two_names_text: (together, Naming.two_names) => (string, string, string);
let two_names:
  (Ctx.t, ~ana: Typ.t, together, list(Typ.t)) => option((int, list_item));
