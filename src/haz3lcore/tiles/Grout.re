open Util;
open Poly;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type shape =
  | Convex
  | Concave;

/* `spaces` are the user's spaces that the hole stands in for: a space typed
 * where a hole belongs becomes the hole. When the hole goes, because the code
 * around it no longer needs it or because it is filled, they come back
 * (`owed_spaces`). When it is deleted, they go with it. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  id: Id.t,
  shape,
  spaces: int,
  /* A written operand marker supplies a type in `1:¿+2`. An editor gap
     left by deleting the first plus in `x:++A` does not. */
  written: bool,
};
let mk = (~id=?, ~spaces=0, ~written=false, shape: shape): t => {
  id: Option.value_or_thunk(id, ~default=Id.mk),
  shape,
  spaces,
  written,
};
let equal = (a: t, b: t) => a.shape == b.shape;
let id = g => g.id;

let is_protected_operand = (~protect, g: t) =>
  switch (g.shape) {
  | Convex => protect(g.id)
  | Concave => false
  };

let shapes = g =>
  switch (g.shape) {
  | Convex => Nib.Shape.(Convex, Convex)
  | Concave => Nib.Shape.(Concave(Precedence.min), Concave(Precedence.min))
  };

/* The shape of grout that fits beside a nib of shape `s`. */
let shape_fitting = (s: Nib.Shape.t): shape =>
  switch (s) {
  | Convex => Concave
  | Concave(_) => Convex
  };

let mk_fits_shape = (~id=?, s: Nib.Shape.t): t =>
  mk(~id?, shape_fitting(s));

let fits_shape = (g: t, s: Nib.Shape.t) =>
  switch (g.shape, s) {
  | (Convex, Convex)
  | (Concave, Concave(_)) => false
  | (Convex, Concave(_))
  | (Concave, Convex) => true
  };

/* The spaces to put where the hole was. */
let owed_spaces = (g: t): list(Secondary.t) =>
  List.init(g.spaces, ~f=_ => Secondary.mk_space(Id.mk()));

/* One hole for several, which owes what they owed. */
let merge = (gs: list(t)): option(t) =>
  switch (gs) {
  | [] => None
  | [g] => Some(g)
  | [hd, ...tl] =>
    let ft = List.last(tl) |> Option.value(~default=hd);
    hd.shape == ft.shape
      ? Some({
          ...hd,
          spaces: List.sum((module Int), gs, ~f=g => g.spaces),
        })
      : None;
  };
