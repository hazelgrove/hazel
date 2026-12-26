open Util;
open Poly;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type shape =
  | Convex
  | Concave;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  id: Id.t,
  shape,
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

/* Semantic completion reads a piece without editing it. The holes a
   regrout adds there belong to that piece, even in a different worker.
   Keep the supply local to one uncached pass so hits on other items
   never shift the sequence. Never spend a pending deletion's id here. */
let deriving = ref(None);
let with_derived_ids = (~salt, owner, f) => {
  let outer = deriving^;
  let n = ref(0);
  deriving :=
    Some(
      () => {
        incr(n);
        Id.derive(~salt=salt ++ Int.to_string(n^), owner);
      },
    );
  Fun.protect(~finally=() => deriving := outer, f);
};

let get_cached_id = () =>
  switch (deriving^) {
  | Some(next) => next()
  | None =>
    switch (grout_cache.contents) {
    | Some(id) =>
      grout_cache := None;
      id;
    | None =>
      grout_cache := None;
      Id.mk();
    }
  };

let mk_fits_shape = (s: Nib.Shape.t): t => {
  id: get_cached_id(),
  shape:
    switch (s) {
    | Convex => Concave
    | Concave(_) => Convex
    },
};

let fits_shape = (g: t, s: Nib.Shape.t) =>
  switch (g.shape, s) {
  | (Convex, Convex)
  | (Concave, Concave(_)) => false
  | (Convex, Concave(_))
  | (Concave, Convex) => true
  };

/* Tracks a grout inserted in lieu of a user-typed space.
 * When consumed, a space should be emitted in its place. */
let suppressed_space: ref(option(Id.t)) = ref(None);

let mark_space_owed = (id: Id.t): unit => suppressed_space := Some(id);

/* Check if grout ID owes a space. Clears ref on match. */
let redeem_space = (id: Id.t): option(Secondary.t) =>
  switch (suppressed_space^) {
  | Some(owed_id) when owed_id == id =>
    suppressed_space := None;
    Some(Secondary.mk_space(Id.mk()));
  | _ => None
  };

/* Check a list of grout for any that owe a space. */
let redeem_space_from = (gs: list(t)): option(Secondary.t) =>
  switch (suppressed_space^) {
  | None => None
  | Some(owed_id) =>
    if (List.exists(~f=(g: t) => g.id == owed_id, gs)) {
      suppressed_space := None;
      Some(Secondary.mk_space(Id.mk()));
    } else {
      None;
    }
  };

/* [f], which regrouts what is only read: no space is redeemed in it, and the
 * one owed still is after it. */
let keeping_owed_space = (f: unit => 'a): 'a => {
  let owed = suppressed_space^;
  suppressed_space := None;
  Fun.protect(~finally=() => suppressed_space := owed, f);
};

let merge = (gs: list(t)): option(t) =>
  switch (gs) {
  | [] => None
  | [hd, ...tl] =>
    switch (ListUtil.split_last_opt(tl)) {
    | None => Some(hd)
    | Some((_, ft)) => hd.shape == ft.shape ? Some(hd) : None
    }
  };
