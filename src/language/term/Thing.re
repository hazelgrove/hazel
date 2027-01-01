open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | One(TyVar.t)
  | Vector(Id.t, list(option(t)))
  | No_thing
  | Some_hidden;

let at_place = (~branching, ~has_holes, place, thing) =>
  Vector(
    branching,
    List.mapi(has_holes, ~f=(i, has_holes) =>
      Int.equal(i, place) ? Some(thing) : has_holes ? None : Some(No_thing)
    ),
  );

let is_of = (branching, thing) =>
  switch (thing) {
  | Vector(id, _) => Id.equal(id, branching)
  | One(_)
  | No_thing
  | Some_hidden => false
  };
let is_vector =
  fun
  | Vector(_)
  | Some_hidden => true
  | No_thing
  | One(_) => false;

let rec has_a_gap = (~of_other=?, thing) =>
  switch (thing) {
  | One(_)
  | No_thing => false
  | Some_hidden => true
  | Vector(id, places) =>
    let default = !Option.exists(of_other, ~f=Id.equal(id));
    List.exists(
      places,
      ~f=Option.value_map(~default, ~f=has_a_gap(~of_other?)),
    );
  };
let rec has_an_empty_place =
  fun
  | No_thing => true
  | One(_)
  | Some_hidden => false
  | Vector(_, places) =>
    List.exists(places, ~f=Option.exists(~f=has_an_empty_place));

let rec union = (a, b) =>
  switch (a, b) {
  | (Some_hidden, it)
  | (it, Some_hidden)
  | (No_thing, it)
  | (it, No_thing) => Some(it)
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

/* The same for two only if they are the same. */
let rec key =
  fun
  | One(x) =>
    switch (TyVar.site(x)) {
    | Some(Binder(id) | PathRoot(id)) => Id.to_string(id)
    | Some(Builtin)
    | None => TyVar.written(x)
    }
  | Some_hidden => "·"
  | No_thing => "-"
  | Vector(id, places) =>
    Id.to_string(id)
    ++ "["
    ++ String.concat(
         ~sep="|",
         List.map(places, ~f=Option.value_map(~default="", ~f=key)),
       )
    ++ "]";
let rec written =
  fun
  | One(x) => Some(TyVar.written(x))
  | Some_hidden
  | No_thing => None
  | Vector(_, places) =>
    List.find_map(List.rev(places), ~f=Option.bind(~f=written));
let name = thing => {
  let called = Option.value(written(thing), ~default="?");
  switch (thing) {
  | One(x) => x
  | Some_hidden
  | No_thing => TyVar.at(called, Builtin)
  | Vector(id, _) =>
    TyVar.at(
      called,
      Binder(Id.derive(~salt="branches:" ++ key(thing), id)),
    )
  };
};
