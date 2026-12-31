[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type t =
  | AnyExp
  | AnyValue;

let token: t => string;
let of_token: string => option(t);
