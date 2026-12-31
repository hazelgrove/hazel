[@deriving (show({ with_path: false }), sexp, yojson)]
type t = string;
let equal: (string, string) => bool;
