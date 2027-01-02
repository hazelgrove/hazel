open Grammar;

[@deriving (show({ with_path: false }), sexp, yojson)]
type typ = Grammar.typ_t(IdTagged.IdTag.t);
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Grammar.known(IdTagged.IdTag.t);
type parts = Grammar.known_parts(IdTagged.IdTag.t);

let nothing: t = {
  at: None,
  parts: Nothing,
};
let is_nothing: t => bool =
  fun
  | { at: None, parts: Nothing } => true
  | { at: _, parts: _ } => false;
let equal = (~typ, a: t, b: t): bool => {
  /* What is known of a module or tuple can share parts across many entries.
     Remember pairs already found equal so comparing two copies stays linear
     in the shared graph instead of exponential in its paths. */
  let found_equal: Lazy.t(ObjectTable.t(parts, list(parts))) =
    lazy(ObjectTable.create());
  let rec go = (a: t, b: t): bool =>
    phys_equal(a, b)
    || Option.equal(typ, a.at, b.at)
    && go_parts(a.parts, b.parts)
  and check = (a: parts, b: parts, compare) => {
    let table = Lazy.force(found_equal);
    let seen = Option.value(ObjectTable.find(table, a), ~default=[]);
    List.mem(seen, b, ~equal=phys_equal)
    || {
      let same = compare();
      if (same) {
        ObjectTable.set(table, a, [b, ...seen]);
      };
      same;
    };
  }
  and go_parts = (a: parts, b: parts): bool =>
    phys_equal(a, b)
    || (
      switch (a, b) {
      | (Nothing, Nothing) => true
      | (Nothing, Entries(_) | Members(_) | Result(_) | Elements(_)) => false
      | (Entries(xs), Entries(ys)) =>
        check(a, b, () => List.equal(go, xs, ys))
      | (Entries(_), Nothing | Members(_) | Result(_) | Elements(_)) => false
      | (Members(xs), Members(ys)) =>
        check(a, b, () =>
          List.equal(
            ((k1, v1), (k2, v2)) => String.equal(k1, k2) && go(v1, v2),
            xs,
            ys,
          )
        )
      | (Members(_), Nothing | Entries(_) | Result(_) | Elements(_)) => false
      | (Result(x), Result(y)) => check(a, b, () => go(x, y))
      | (Result(_), Nothing | Entries(_) | Members(_) | Elements(_)) => false
      | (Elements(x), Elements(y)) => check(a, b, () => go(x, y))
      | (Elements(_), Nothing | Entries(_) | Members(_) | Result(_)) => false
      }
    );
  go(a, b);
};
let at = (path: typ): t => {
  at: Some(path),
  parts: Nothing,
};

let hole = at(IdTagged.fresh(Unknown(Internal): typ_term(_)));
let is_a_hole = (path: typ) =>
  switch (path.term) {
  | Unknown(_) => true
  /* Any other path names a thing. */
  | _ => false
  };
let is_hole = ({ at, _ }: t) => Option.exists(at, ~f=is_a_hole);

let of_parts = (parts): t => {
  at: None,
  parts,
};
let entries = ks =>
  !List.is_empty(ks) && List.for_all(ks, ~f=is_nothing)
    ? nothing : of_parts(Entries(ks));
let members = ks =>
  switch (List.filter(ks, ~f=((_, k)) => !is_nothing(k))) {
  | [] => nothing
  | ks => of_parts(Members(ks))
  };
let result = k => is_nothing(k) ? nothing : of_parts(Result(k));
let elements = k => is_nothing(k) ? nothing : of_parts(Elements(k));

/* `•.m = •`, `•(P) = •`: a part of a thing that depends on a hole does, too, unless it
   is known which one it is. */
let part_of = (k, part) =>
  is_hole(k) && Option.is_none(part.at)
    ? {
      ...part,
      at: hole.at,
    }
    : part;
let any_name = "";
let entry = (k: t, i) =>
  part_of(
    k,
    switch (k.parts) {
    | Entries(ks) => Option.value(List.nth(ks, i), ~default=nothing)
    | Nothing
    | Members(_)
    | Result(_)
    | Elements(_) => nothing
    },
  );
let member = (k: t, name) =>
  part_of(
    k,
    switch (k.parts) {
    | Members(ks) =>
      let find = List.Assoc.find(ks, ~equal=String.equal);
      Option.first_some(find(name), find(any_name))
      |> Option.value(~default=nothing);
    | Nothing
    | Entries(_)
    | Result(_)
    | Elements(_) => nothing
    },
  );
let result_of = (k: t) =>
  part_of(
    k,
    switch (k.parts) {
    | Result(k) => k
    | Nothing
    | Entries(_)
    | Members(_)
    | Elements(_) => nothing
    },
  );
let element_of = (k: t) =>
  part_of(
    k,
    switch (k.parts) {
    | Elements(k) => k
    | Nothing
    | Entries(_)
    | Members(_)
    | Result(_) => nothing
    },
  );

/* RULE. What is known of a module is one object, however many names hold it. So
   whoever goes through it asks for each once, and what has not changed stays the
   object that it was.

   [made]: what the parts gone through became, for a walk through types that goes
   through what is known in many of them. */
type made = Lazy.t(ObjectTable.t(parts, parts));
let made = (): made => lazy(ObjectTable.create());

/* [f] of the parts that [through] goes into. */
let map_through =
    (~through: parts => bool, ~made: made, ~f: typ => option(typ)): (t => t) => {
  let rec go = ({ at, parts } as k: t): t => {
    let at' = Option.bind(at, ~f);
    let parts' = go_parts(parts);
    Option.equal(phys_equal, at, at') && phys_equal(parts, parts')
      ? k
      : {
        at: at',
        parts: parts',
      };
  }
  and go_parts = parts =>
    switch (parts) {
    | Nothing => parts
    | Entries(_)
    | Members(_)
    | Result(_)
    | Elements(_) when !through(parts) => parts
    | Entries(ks) => once(parts, ks, x => entries(x))
    | Members(named) =>
      let (names, ks) = List.unzip(named);
      once(parts, ks, ks => members(List.zip_exn(names, ks)));
    | Result(k) => once(parts, [k], ks => result(List.hd_exn(ks)))
    | Elements(k) => once(parts, [k], ks => elements(List.hd_exn(ks)))
    }
  and once = (parts, ks, make) =>
    ObjectTable.find_or_add(
      Lazy.force(made),
      parts,
      () => {
        let ks' = List.map(ks, ~f=go);
        List.for_all2_exn(ks, ks', ~f=phys_equal) ? parts : make(ks').parts;
      },
    );
  go;
};
let map = (~through=_ => true, ~made=made(), ~f, k) =>
  map_through(~through, ~made, ~f, k);
let map_members = (~through=_ => true, ~f, k) =>
  map_through(
    ~through=
      fun
      | Members(_) as parts => through(parts)
      | Nothing
      | Entries(_)
      | Result(_)
      | Elements(_) => false,
    ~made=made(),
    ~f=path => Some(f(path)),
    k,
  );

let paths = (k: t) => {
  let found = ref([]);
  let _ =
    map(
      k,
      ~f=path => {
        found := [path, ...found^];
        Some(path);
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

/* Those with a way of one length after the other, in order. [is_new]: whether the parts
   of what is at a place are gone through. */
let places_by = (~is_new: ((option(typ), place), parts) => bool, k: t) => {
  let below = level =>
    List.concat_map(level, ~f=((way, { at, parts })) =>
      switch (parts) {
      | Members(ks) when is_new((at, List.rev(way)), parts) =>
        List.stable_sort(ks, ~compare=((a, _), (b, _)) =>
          String.compare(a, b)
        )
        |> List.map(~f=((name, k)) => ([name, ...way], k))
      | Members(_)
      /* Only a module has a name for itself, by which its types speak of its members. */
      | Nothing
      | Entries(_)
      | Result(_)
      | Elements(_) => []
      }
    );
  Sequence.unfold(~init=lazy([([], k)]), ~f=level =>
    switch (Lazy.force(level)) {
    | [] => None
    | [_, ..._] as level =>
      Some((Sequence.of_list(level), lazy(below(level))))
    }
  )
  |> Sequence.concat
  |> Sequence.filter_map(~f=((way, { at, _ })) =>
       Option.map(at, ~f=path => (path, List.rev(way)))
     );
};
let places = places_by(~is_new=(_, _) => true);
/* What is met again was met at a place before this one, and each of its parts too. */
let first_places = (~goes_below=_ => true, k) => {
  let gone_through = ObjectTable.create();
  let is_new = ((at, place), parts) =>
    Option.for_all(at, ~f=path => goes_below((path, place)))
    && Option.is_none(ObjectTable.find(gone_through, parts))
    && {
      ObjectTable.set(gone_through, parts, ());
      true;
    };
  Sequence.to_list(places_by(~is_new, k));
};
