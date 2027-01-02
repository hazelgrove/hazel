module Shape: {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t =
    | Convex
    | Concave(Precedence.t);
  let concave: (~p: Precedence.t=?, unit) => t;
  let right_takes_operand: (~right: Precedence.t, t) => bool;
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
