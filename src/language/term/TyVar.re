type site =
  | Builtin
  | Binder(Id.t)
  | Opened(int);

type t =
  | Written(string)
  /* The [n]th renaming of a binder written as the string, n >= 1. */
  | Renamed(string, int)
  /* The binding written as the string at the site. */
  | At(string, site)
  /* The binder [n] of its type's binders out, written as the string. */
  | Bound(string, int);

let of_written = x => Written(x);

let at = (x: string, site: site): t => At(x, site);

let bound = (x: string, n: int): t => Bound(x, n);

let written =
  fun
  | Written(x)
  | Renamed(x, _)
  | At(x, _)
  | Bound(x, _) => x;

let as_written =
  fun
  | Written(x) => Some(x)
  | Renamed(_)
  | At(_)
  | Bound(_) => None;

let site =
  fun
  | At(_, site) => Some(site)
  | Written(_)
  | Renamed(_)
  | Bound(_) => None;

let index =
  fun
  | Bound(_, n) => Some(n)
  | Written(_)
  | Renamed(_)
  | At(_) => None;

let site_rank =
  fun
  | Builtin => 0
  | Binder(_) => 1
  | Opened(_) => 2;

let compare_site = (s: site, t: site): int =>
  switch (s, t) {
  | (Binder(i), Binder(j)) => Id.compare(i, j)
  | (Opened(n), Opened(m)) => Int.compare(n, m)
  | (Builtin | Binder(_) | Opened(_), _) =>
    Int.compare(site_rank(s), site_rank(t))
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
  /* which binder, whatever either is written as */
  | (Bound(_, n), Bound(_, m)) => Int.equal(n, m)
  | (Written(_), Renamed(_) | At(_) | Bound(_))
  | (Renamed(_), Written(_) | At(_) | Bound(_))
  | (At(_), Written(_) | Renamed(_) | Bound(_))
  | (Bound(_), Written(_) | Renamed(_) | At(_)) => false
  };

let rank =
  fun
  | Written(_) => 0
  | Renamed(_) => 1
  | At(_) => 2
  | Bound(_) => 3;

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
  | (Bound(_, n), Bound(_, m)) => Int.compare(n, m)
  | (Written(_) | Renamed(_) | At(_) | Bound(_), _) =>
    Int.compare(rank(x), rank(y))
  };

/* On what equal compares: a bound variable's number, not its name. */
let hash =
  fun
  | Written(x)
  | Renamed(x, _)
  | At(x, _) => String.hash(x)
  | Bound(_, n) => Int.hash(n);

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
        | At(_)
        | Bound(_) => written(x)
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
  | At(x, Opened(n)) => Format.fprintf(fmt, "%s@open%d", x, n)
  | Bound(x, n) => Format.fprintf(fmt, "%s#%d", x, n)
  };

let show = (x: t): string => Format.asprintf("%a", pp, x);

/* A written name serializes as the string it was before type variables
   were structured, so saved terms still load. */
let sexp_of_t: t => Sexp.t =
  fun
  | Written(x) => Atom(x)
  | Renamed(x, n) => List([Atom(x), Atom(Int.to_string(n))])
  | At(x, Builtin) => List([Atom(x), Atom("at"), Atom("builtin")])
  | At(x, Binder(id)) => List([Atom(x), Atom("at"), Id.sexp_of_t(id)])
  | At(x, Opened(n)) =>
    List([Atom(x), Atom("open"), Atom(Int.to_string(n))])
  | Bound(x, n) =>
    List([Atom(x), Atom("bound"), Atom(Int.to_string(n))]);

let t_of_sexp: Sexp.t => t =
  fun
  | Atom(x) => Written(x)
  | List([Atom(x), Atom(n)]) => Renamed(x, Int.of_string(n))
  | List([Atom(x), Atom("at"), Atom("builtin")]) => At(x, Builtin)
  | List([Atom(x), Atom("at"), id]) => At(x, Binder(Id.t_of_sexp(id)))
  | List([Atom(x), Atom("open"), Atom(n)]) =>
    At(x, Opened(Int.of_string(n)))
  | List([Atom(x), Atom("bound"), Atom(n)]) => Bound(x, Int.of_string(n))
  | sexp => raise(Sexp.Of_sexp_error(Failure("TyVar.t_of_sexp"), sexp));

let yojson_of_t: t => Yojson.Safe.t =
  fun
  | Written(x) => `String(x)
  | Renamed(x, n) => `List([`String(x), `Int(n)])
  | At(x, Builtin) => `List([`String(x), `String("builtin")])
  | At(x, Binder(id)) => `List([`String(x), Id.yojson_of_t(id)])
  | At(x, Opened(n)) => `List([`String(x), `String("open"), `Int(n)])
  | Bound(x, n) => `List([`String(x), `String("bound"), `Int(n)]);

let t_of_yojson: Yojson.Safe.t => t =
  fun
  | `String(x) => Written(x)
  | `List([`String(x), `Int(n)]) => Renamed(x, n)
  | `List([`String(x), `String("builtin")]) => At(x, Builtin)
  | `List([`String(x), `String("open"), `Int(n)]) => At(x, Opened(n))
  | `List([`String(x), `String("bound"), `Int(n)]) => Bound(x, n)
  | `List([`String(x), id]) => At(x, Binder(Id.t_of_yojson(id)))
  | json =>
    raise(
      Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error(
        Failure("TyVar.t_of_yojson"),
        json,
      ),
    );
