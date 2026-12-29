[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  | Pass
  | Fail
  | Indet;
let to_string: t => string;
let join_all: list(t) => t;
