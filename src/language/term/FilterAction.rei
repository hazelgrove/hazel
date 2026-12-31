[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type action =
  | Step
  | Eval;
[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type count =
  | One
  | All;
[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type t = (action, count);
let string_of_t: t => string;
let t_of_string: string => option(t);
