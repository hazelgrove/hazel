[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type warning_pat =
  | UnusedVar(string);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type list_item =
  | Pat(warning_pat);
let var_is_unused: (CoCtx.t, string) => list(list_item);
