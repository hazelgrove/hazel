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
  [@default 0] [@sexp_drop_default (==)] [@yojson_drop_default (==)]
  spaces: int,
};
let mk = (~id=?, ~spaces=0, shape: shape): t => {
  id: Option.value_or_thunk(id, ~default=Id.mk),
  shape,
  spaces,
};
let equal = (a: t, b: t) => a.shape == b.shape;
let id = g => g.id;

let shapes = g =>
  switch (g.shape) {
  | Convex => Nib.Shape.(Convex, Convex)
  | Concave => Nib.Shape.(Concave(Precedence.min), Concave(Precedence.min))
  };

let grout_cache: ref(option(Id.t)) = ref(None);

let cache_id = (id: option(Id.t)) => {
  grout_cache := id;
};

let get_cached_id = () =>
  switch (grout_cache.contents) {
  | Some(id) =>
    grout_cache := None;
    id;
  | None =>
    grout_cache := None;
    Id.mk();
  };

/* The shape of grout that fits beside a nib of shape `s`. */
let shape_fitting = (s: Nib.Shape.t): shape =>
  switch (s) {
  | Convex => Concave
  | Concave(_) => Convex
  };

let mk_fits_shape = (s: Nib.Shape.t): t =>
  mk(~id=get_cached_id(), shape_fitting(s));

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
  | [hd, ...tl] =>
    let ft = List.last(tl) |> Option.value(~default=hd);
    hd.shape == ft.shape
      ? Some({
          ...hd,
          spaces: List.sum((module Int), gs, ~f=g => g.spaces),
        })
      : None;
  };
