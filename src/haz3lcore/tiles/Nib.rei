module Shape: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t =
    | Convex
    | Concave(Language.Precedence.t);
  let concave: (~p: Language.Precedence.t=?, unit) => t;
  let fits: (t, t) => bool;
  let flip: t => t;
  let absolute: (Util.Direction.t, t) => Util.Direction.t;
  let direction_of: (Util.Direction.t, t) => Util.Direction.t;
};
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  shape: Shape.t,
  sort: Sort.t,
};
let shape: t => Shape.t;
