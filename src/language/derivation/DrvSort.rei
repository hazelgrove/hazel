[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type t =
  | Jdmt
  | Ctx
  | Prop
  | Exp
  | Pat
  | Typ
  | TPat;
let class_of: t => string;
let to_string: t => string;
let to_string_short: t => string;
