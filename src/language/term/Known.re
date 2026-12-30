open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  at: option(TermBase.typ_t),
  parts,
}
and parts =
  | Nothing
  | Entries(list(t))
  | Members(list((string, t)))
  | Result(t)
  | Elements(t);

let nothing = {
  at: None,
  parts: Nothing,
};
let is_nothing =
  fun
  | { at: None, parts: Nothing } => true
  | { at: _, parts: _ } => false;
let at = path => {
  at: Some(path),
  parts: Nothing,
};

let of_parts = parts => {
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

let entry = ({ parts, _ }, i) =>
  switch (parts) {
  | Entries(ks) => Option.value(List.nth(ks, i), ~default=nothing)
  | Nothing
  | Members(_)
  | Result(_)
  | Elements(_) => nothing
  };
let member = ({ parts, _ }, name) =>
  switch (parts) {
  | Members(ks) =>
    List.Assoc.find(ks, name, ~equal=String.equal)
    |> Option.value(~default=nothing)
  | Nothing
  | Entries(_)
  | Result(_)
  | Elements(_) => nothing
  };
let result_of = ({ parts, _ }) =>
  switch (parts) {
  | Result(k) => k
  | Nothing
  | Entries(_)
  | Members(_)
  | Elements(_) => nothing
  };
let element_of = ({ parts, _ }) =>
  switch (parts) {
  | Elements(k) => k
  | Nothing
  | Entries(_)
  | Members(_)
  | Result(_) => nothing
  };

/* [k] with [parts] of its own kind. */
let with_parts = (at, made: t) => {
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

let rec common = (~same, a: t, b: t): t => {
  let go = common(~same);
  let at =
    switch (a.at, b.at) {
    | (Some(p), Some(q)) when same(p, q) => Some(p)
    | (Some(_) | None, _) => None
    };
  switch (a.parts, b.parts) {
  | (Entries(xs), Entries(ys)) when List.length(xs) == List.length(ys) =>
    with_parts(at, entries(List.map2_exn(xs, ys, ~f=go)))
  | (Members(xs), Members(_)) =>
    with_parts(
      at,
      members(
        List.map(xs, ~f=((name, k)) => (name, go(k, member(b, name)))),
      ),
    )
  | (Result(x), Result(y)) => with_parts(at, result(go(x, y)))
  | (Elements(x), Elements(y)) => with_parts(at, elements(go(x, y)))
  | (Nothing | Entries(_) | Members(_) | Result(_) | Elements(_), _) =>
    with_parts(at, nothing)
  };
};
