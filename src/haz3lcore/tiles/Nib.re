open Util;

module Shape = {
  [@deriving (show({ with_path: false }), sexp, yojson, eq)]
  type t =
    | Convex
    | Concave(Precedence.t);

  let concave = (~p=?, ()) => {
    let p = Option.value(p, ~default=Precedence.min);
    Concave(p);
  };

  let fits = (l: t, r: t) =>
    switch (l, r) {
    | (Convex, Concave(_))
    | (Concave(_), Convex) => true
    | (Convex, Convex)
    | (Concave(_), Concave(_)) => false
    };

  /* Can an incoming operator take the operand at this right edge? */
  let right_takes_operand = (~right, shape: t) =>
    switch (shape) {
    | Concave(left) => Precedence.right_takes_operand(~left, ~right)
    | Convex => false
    };

  let flip =
    fun
    | Convex => concave()
    | Concave(_) => Convex;

  let absolute = (d: Direction.t, s: t): Direction.t =>
    /* The direction an s-shaped nib on the d-hand side is facing */
    switch (s) {
    | Convex => d
    | Concave(_) => Direction.toggle(d)
    };

  let direction_of = (d: Direction.t, shape: t): Direction.t =>
    switch (shape) {
    | Convex => d
    | Concave(_) => Direction.toggle(d)
    };
};

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  shape: Shape.t,
  sort: Sort.t,
};

let shape = n => n.shape;
