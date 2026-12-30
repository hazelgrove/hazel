[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = string;
let uppercase_chars: string;
let next_name: t => string;
let free_name: (t, list(t)) => t;
