open Grammar;

[@deriving (show({ with_path: false }), sexp, yojson)]
type typ = Grammar.typ_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Grammar.known(IdTagged.IdTag.t);

let nothing: t = {
  at: None,
  parts: Nothing,
};
let is_nothing: t => bool =
  fun
  | { at: None, parts: Nothing } => true
  | { at: _, parts: _ } => false;
let at = (path: typ): t => {
  at: Some(path),
  parts: Nothing,
};

let of_parts = (parts): t => {
  at: None,
  parts,
};
let entries = ks =>
  List.for_all(ks, ~f=is_nothing) ? nothing : of_parts(Entries(ks));
let members = ks =>
  switch (List.filter(ks, ~f=((_, k)) => !is_nothing(k))) {
  | [] => nothing
  | ks => of_parts(Members(ks))
  };
let result = k => is_nothing(k) ? nothing : of_parts(Result(k));
let elements = k => is_nothing(k) ? nothing : of_parts(Elements(k));

let entry = ({ parts, _ }: t, i) =>
  switch (parts) {
  | Entries(ks) => Option.value(List.nth(ks, i), ~default=nothing)
  | Nothing
  | Members(_)
  | Result(_)
  | Elements(_) => nothing
  };
let member = ({ parts, _ }: t, name) =>
  switch (parts) {
  | Members(ks) =>
    List.Assoc.find(ks, name, ~equal=String.equal)
    |> Option.value(~default=nothing)
  | Nothing
  | Entries(_)
  | Result(_)
  | Elements(_) => nothing
  };
let result_of = ({ parts, _ }: t) =>
  switch (parts) {
  | Result(k) => k
  | Nothing
  | Entries(_)
  | Members(_)
  | Elements(_) => nothing
  };
let element_of = ({ parts, _ }: t) =>
  switch (parts) {
  | Elements(k) => k
  | Nothing
  | Entries(_)
  | Members(_)
  | Result(_) => nothing
  };

/* [k] with [parts] of its own kind. */
let with_parts = (at, made: t): t => {
  ...made,
  at,
};

let rec map = (~f, k: t): t => {
  let go = map(~f);
  let at = Option.bind(k.at, ~f);
  switch (k.parts) {
  | Nothing => with_parts(at, nothing)
  | Entries(ks) => with_parts(at, entries(List.map(ks, ~f=go)))
  | Members(ks) =>
    with_parts(
      at,
      members(List.map(ks, ~f=((name, k)) => (name, go(k)))),
    )
  | Result(k) => with_parts(at, result(go(k)))
  | Elements(k) => with_parts(at, elements(go(k)))
  };
};

let rec map_members = (~f, k: t): t => {
  at: Option.map(k.at, ~f),
  parts:
    switch (k.parts) {
    | Members(ks) =>
      Members(List.map(ks, ~f=((name, k)) => (name, map_members(~f, k))))
    | (Nothing | Entries(_) | Result(_) | Elements(_)) as parts => parts
    },
};

let paths = (k: t) => {
  let found = ref([]);
  let _ =
    map(
      k,
      ~f=p => {
        found := [p, ...found^];
        Some(p);
      },
    );
  List.rev(found^);
};

type place = list(string);
let compare_places = (a: place, b: place) =>
  switch (Int.compare(List.length(a), List.length(b))) {
  | 0 => List.compare(String.compare, a, b)
  | shorter => shorter
  };

let places = (k: t): list((typ, place)) => {
  let rec go = (way, { at, parts }: t) =>
    Option.to_list(Option.map(at, ~f=p => (p, List.rev(way))))
    @ (
      switch (parts) {
      | Members(ks) =>
        List.concat_map(ks, ~f=((name, k)) => go([name, ...way], k))
      /* No path leads to a part of these. */
      | Nothing
      | Entries(_)
      | Result(_)
      | Elements(_) => []
      }
    );
  go([], k)
  |> List.stable_sort(~compare=((_, a), (_, b)) => compare_places(a, b));
};
