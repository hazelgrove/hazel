[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type shape =
  | Convex
  | Concave;
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  id: Util.Id.t,
  shape,
  [@default 0] [@sexp_drop_default (==)] [@yojson_drop_default (==)]
  spaces: int,
};
let mk: (~id: Util.Id.t=?, ~spaces: int=?, shape) => t;
let equal: (t, t) => bool;
let id: t => Util.Id.t;
let shapes: t => (Nib.Shape.t, Nib.Shape.t);
let cache_id: option(Util.Id.t) => unit;
let shape_fitting: Nib.Shape.t => shape;
let mk_fits_shape: Nib.Shape.t => t;
let fits_shape: (t, Nib.Shape.t) => bool;
let owed_spaces: t => list(Secondary.t);
let merge: list(t) => option(t);
