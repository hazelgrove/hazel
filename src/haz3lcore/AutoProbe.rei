[@deriving (show({ with_path: false }), yojson, eq)]
type t =
  | Off
  | Caret
  | All;
let sexp_of_t: t => Sexplib.Sexp.t;
let t_of_sexp: Sexplib.Sexp.t => t;
