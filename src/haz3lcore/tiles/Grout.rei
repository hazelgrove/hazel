[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type shape =
  | Convex
  | Concave;
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  id: Util.Id.t,
  shape,
};
let equal: (t, t) => bool;
let id: t => Util.Id.t;
let shapes: t => (Nib.Shape.t, Nib.Shape.t);
let cache_id: option(Util.Id.t) => unit;
let shape_fitting: Nib.Shape.t => shape;
let mk_fits_shape: Nib.Shape.t => t;
let fits_shape: (t, Nib.Shape.t) => bool;
let suppressed_spaces: ref(list(Util.Id.t));
let mark_space_owed: Util.Id.t => unit;
let owes_space: Util.Id.t => bool;
let redeem_space: Util.Id.t => option(Secondary.t);
let redeem_space_from: list(t) => option(Secondary.t);
let merge: list(t) => option(t);
