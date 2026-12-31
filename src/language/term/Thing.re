open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | One(TyVar.t)
  | Vector(Id.t, list(option(t)));

let at_place = (~branching, ~of_, place, thing) =>
  Vector(
    branching,
    List.init(of_, ~f=i => Option.some_if(Int.equal(i, place), thing)),
  );

let is_of = (branching, thing) =>
  switch (thing) {
  | Vector(id, _) => Id.equal(id, branching)
  | One(_) => false
  };

let rec has_a_gap =
  fun
  | One(_) => false
  | Vector(_, places) =>
    List.exists(places, ~f=Option.value_map(~default=true, ~f=has_a_gap));

let rec union = (a, b) =>
  switch (a, b) {
  | (One(x), One(y)) => Option.some_if(TyVar.equal(x, y), a)
  | (Vector(id1, xs), Vector(id2, ys)) when Id.equal(id1, id2) =>
    let at_one_place = (x, y) =>
      switch (x, y) {
      | (Some(x), Some(y)) => Option.map(union(x, y), ~f=both => Some(both))
      | (Some(_) as it, None)
      | (None, it) => Some(it)
      };
    switch (List.map2(xs, ys, ~f=at_one_place)) {
    | Ok(places) =>
      Option.map(Option.all(places), ~f=places => Vector(id1, places))
    | Unequal_lengths => None
    };
  | (One(_) | Vector(_), _) => None
  };

let has_all_of = (a, b) => Option.exists(union(a, b), ~f=equal(a));

/* The same for two only if they are the same. */
let rec key =
  fun
  | One(x) =>
    switch (TyVar.site(x)) {
    | Some(Binder(id) | PathRoot(id)) => Id.to_string(id)
    | Some(Builtin)
    | None => TyVar.written(x)
    }
  | Vector(id, places) =>
    Id.to_string(id)
    ++ "["
    ++ String.concat(
         ~sep="|",
         List.map(places, ~f=Option.value_map(~default="", ~f=key)),
       )
    ++ "]";
let rec hidden_name =
  fun
  | One(x) =>
    Option.map(TyVar.site(x), ~f=(_: TyVar.site) => TyVar.written(x))
  | Vector(_, places) =>
    List.find_map(List.rev(places), ~f=Option.bind(~f=hidden_name));
let hides = thing => Option.is_some(hidden_name(thing));
let rec no_other = (a, b) =>
  switch (a, b) {
  | (_, b) when !hides(b) => true
  | (Vector(id1, xs), Vector(id2, ys)) when Id.equal(id1, id2) =>
    let at_one_place = (x, y) =>
      switch (x, y) {
      | (Some(x), Some(y)) => no_other(x, y)
      | (None, _)
      | (_, None) => false
      };
    switch (List.for_all2(xs, ys, ~f=at_one_place)) {
    | Ok(all) => all
    | Unequal_lengths => false
    };
  | (One(_) | Vector(_), _) => equal(a, b)
  };
let name = thing =>
  switch (thing) {
  | One(x) => x
  | Vector(id, _) =>
    TyVar.at(
      Option.value(hidden_name(thing), ~default="?"),
      Binder(Id.derive(~salt="branches:" ++ key(thing), id)),
    )
  };
