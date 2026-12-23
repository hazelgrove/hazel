type site =
  | Builtin
  | Binder(Id.t);

type t =
  | Written(string)
  /* The [n]th renaming of a binder written as the string, n >= 1. */
  | Renamed(string, int)
  /* The binding written as the string at the site. */
  | At(string, site);

let of_written = x => Written(x);

let at = (x: string, site: site): t => At(x, site);

let written =
  fun
  | Written(x)
  | Renamed(x, _)
  | At(x, _) => x;

let as_written =
  fun
  | Written(x) => Some(x)
  | Renamed(_)
  | At(_) => None;

let named_at = (x: t, id: Id.t): t =>
  switch (as_written(x)) {
  | None => x
  | Some(written) => at(written, Binder(id))
  };

let site =
  fun
  | At(_, site) => Some(site)
  | Written(_)
  | Renamed(_) => None;

let compare_site = (s: site, t: site): int =>
  switch (s, t) {
  | (Binder(i), Binder(j)) => Id.compare(i, j)
  | (Builtin, Builtin) => 0
  | (Builtin, Binder(_)) => (-1)
  | (Binder(_), Builtin) => 1
  };

let equal_site = (s: site, t: site): bool => compare_site(s, t) == 0;

let fresh = (~taken: t => bool, x: t): t => {
  let rec from = n => {
    let x' = Renamed(written(x), n);
    taken(x') ? from(n + 1) : x';
  };
  from(1);
};

let equal = (x: t, y: t): bool =>
  switch (x, y) {
  | (Written(x), Written(y)) => String.equal(x, y)
  | (Renamed(x, n), Renamed(y, m)) =>
    String.equal(x, y) && Int.equal(n, m)
  | (At(x, s), At(y, t)) => String.equal(x, y) && equal_site(s, t)
  | (Written(_), Renamed(_) | At(_))
  | (Renamed(_), Written(_) | At(_))
  | (At(_), Written(_) | Renamed(_)) => false
  };

let rank =
  fun
  | Written(_) => 0
  | Renamed(_) => 1
  | At(_) => 2;

let compare = (x: t, y: t): int =>
  switch (x, y) {
  | (Written(x), Written(y)) => String.compare(x, y)
  | (Renamed(x, n), Renamed(y, m)) =>
    switch (String.compare(x, y)) {
    | 0 => Int.compare(n, m)
    | c => c
    }
  | (At(x, s), At(y, t)) =>
    switch (String.compare(x, y)) {
    | 0 => compare_site(s, t)
    | c => c
    }
  | (Written(_) | Renamed(_) | At(_), _) => Int.compare(rank(x), rank(y))
  };

/* Equal variables have the same written name, so they hash alike. */
let hash = (x: t): int => String.hash(written(x));

let written_apart = (xs: list(t)): (t => string) => {
  let xs = List.dedup_and_sort(xs, ~compare);
  let clashes = x =>
    List.exists(xs, ~f=y =>
      !equal(x, y) && String.equal(written(x), written(y))
    );
  let taken = ref(List.map(xs, ~f=written));
  let numbered = (name, n) => {
    let rec from = n => {
      let name' = name ++ Int.to_string(n);
      List.mem(taken^, name', ~equal=String.equal) ? from(n + 1) : name';
    };
    let name' = from(n);
    taken := [name', ...taken^];
    name';
  };
  /* Named as each is first asked for, so the numbers in use are the lowest. */
  let named = ref([]);
  x =>
    switch (List.Assoc.find(named^, x, ~equal)) {
    | Some(name) => name
    | None =>
      let name =
        switch (x) {
        | Renamed(name, n) when clashes(x) => numbered(name, n)
        | Written(name)
        | At(name, _) when clashes(x) => numbered(name, 1)
        | Written(_)
        | Renamed(_)
        | At(_) => written(x)
        };
      named := [(x, name), ...named^];
      name;
    };
};

/* For debugging only: a renaming prints with its number after a `/`. */
let pp = (fmt: Format.formatter, x: t): unit =>
  switch (x) {
  | Written(x) => Format.fprintf(fmt, "%s", x)
  | Renamed(x, n) => Format.fprintf(fmt, "%s/%d", x, n)
  | At(x, Builtin) => Format.fprintf(fmt, "%s@builtin", x)
  | At(x, Binder(id)) => Format.fprintf(fmt, "%s@%s", x, Id.to_string(id))
  };

let show = (x: t): string => Format.asprintf("%a", pp, x);

/* A written name serializes as the string it was before type variables
   were structured, so saved terms still load. */
let sexp_of_t: t => Sexp.t =
  fun
  | Written(x) => Atom(x)
  | Renamed(x, n) => List([Atom(x), Atom(Int.to_string(n))])
  | At(x, Builtin) => List([Atom(x), Atom("at"), Atom("builtin")])
  | At(x, Binder(id)) => List([Atom(x), Atom("at"), Id.sexp_of_t(id)]);

let t_of_sexp: Sexp.t => t =
  fun
  | Atom(x) => Written(x)
  | List([Atom(x), Atom(n)]) => Renamed(x, Int.of_string(n))
  | List([Atom(x), Atom("at"), Atom("builtin")]) => At(x, Builtin)
  | List([Atom(x), Atom("at"), id]) => At(x, Binder(Id.t_of_sexp(id)))
  | sexp => raise(Sexp.Of_sexp_error(Failure("TyVar.t_of_sexp"), sexp));

let yojson_of_t: t => Yojson.Safe.t =
  fun
  | Written(x) => `String(x)
  | Renamed(x, n) => `List([`String(x), `Int(n)])
  | At(x, Builtin) => `List([`String(x), `String("builtin")])
  | At(x, Binder(id)) => `List([`String(x), Id.yojson_of_t(id)]);

let t_of_yojson: Yojson.Safe.t => t =
  fun
  | `String(x) => Written(x)
  | `List([`String(x), `Int(n)]) => Renamed(x, n)
  | `List([`String(x), `String("builtin")]) => At(x, Builtin)
  | `List([`String(x), id]) => At(x, Binder(Id.t_of_yojson(id)))
  | json =>
    raise(
      Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error(
        Failure("TyVar.t_of_yojson"),
        json,
      ),
    );
