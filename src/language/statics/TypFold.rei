[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type kind =
  | Shape
  | Gone;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  at: list(int),
  kind,
};
let query: (TypSlice.t, list(t)) => TypSlice.t;
let at: (list(t), list(int)) => option(t);
let cycle: (Typ.t, list(t), list(int)) => list(t);
let of_query: (TypSlice.t, TypSlice.t) => list(t);
