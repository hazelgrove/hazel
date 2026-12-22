[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  | InvalidBuiltin(string);
exception Exception(t);
