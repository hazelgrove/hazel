[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type shape =
  | Convex
  | Concave;
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  id: Util.Id.t,
  shape,
  spaces: int,
  /* A written operand marker supplies a type in `1:¿+2`. An editor gap
     left by deleting the first plus in `x:++A` does not. */
  [@yojson.default false] [@sexp.default false] [@sexp_drop_default.sexp]
  written: bool,
};
let mk: (~id: Util.Id.t=?, ~spaces: int=?, ~written: bool=?, shape) => t;
let equal: (t, t) => bool;
let id: t => Util.Id.t;
let shapes: t => (Nib.Shape.t, Nib.Shape.t);
let shape_fitting: Nib.Shape.t => shape;
let mk_fits_shape: (~id: Util.Id.t=?, Nib.Shape.t) => t;
let fits_shape: (t, Nib.Shape.t) => bool;
let owed_spaces: t => list(Secondary.t);
let merge: list(t) => option(t);
