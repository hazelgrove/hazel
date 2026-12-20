[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  id: Util.Id.t,
  name: string,
};
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type s = list(t);
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type site = {
  id: Util.Id.t,
  bound: s,
};
let variable_names: s => list(string);
