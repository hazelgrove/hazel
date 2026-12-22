type t =
  | Written(string)
  /* The [n]th renaming of a binder written as the string, n >= 1. */
  | Renamed(string, int);

let of_written = x => Written(x);

let written =
  fun
  | Written(x)
  | Renamed(x, _) => x;

let as_written =
  fun
  | Written(x) => Some(x)
  | Renamed(_) => None;

let tag =
  fun
  | Written(_) => None
  | Renamed(_, n) => Some(Int.to_string(n));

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
  | (Written(_), Renamed(_))
  | (Renamed(_), Written(_)) => false
  };

let compare = (x: t, y: t): int =>
  switch (x, y) {
  | (Written(x), Written(y)) => String.compare(x, y)
  | (Renamed(x, n), Renamed(y, m)) =>
    switch (String.compare(x, y)) {
    | 0 => Int.compare(n, m)
    | c => c
    }
  | (Written(_), Renamed(_)) => (-1)
  | (Renamed(_), Written(_)) => 1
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
  /* Renamings first, so each takes its own number where it is free. */
  let (renamings, writtens) =
    List.partition_tf(xs, ~f=x => Option.is_none(as_written(x)));
  let named =
    List.map(renamings @ writtens, ~f=x =>
      switch (x) {
      | Renamed(name, n) when clashes(x) => (x, numbered(name, n))
      | Written(name) when clashes(x) => (x, numbered(name, 1))
      | Written(_)
      | Renamed(_) => (x, written(x))
      }
    );
  x => Option.value(List.Assoc.find(named, x, ~equal), ~default=written(x));
};

/* For debugging only: a renaming prints with its number after a `/`. */
let pp = (fmt: Format.formatter, x: t): unit =>
  switch (x) {
  | Written(x) => Format.fprintf(fmt, "%s", x)
  | Renamed(x, n) => Format.fprintf(fmt, "%s/%d", x, n)
  };

let show = (x: t): string => Format.asprintf("%a", pp, x);

/* A written name serializes as the string it was before type variables
   were structured, so saved terms still load. */
let sexp_of_t: t => Sexp.t =
  fun
  | Written(x) => Atom(x)
  | Renamed(x, n) => List([Atom(x), Atom(Int.to_string(n))]);

let t_of_sexp: Sexp.t => t =
  fun
  | Atom(x) => Written(x)
  | List([Atom(x), Atom(n)]) => Renamed(x, Int.of_string(n))
  | sexp => raise(Sexp.Of_sexp_error(Failure("TyVar.t_of_sexp"), sexp));

let yojson_of_t: t => Yojson.Safe.t =
  fun
  | Written(x) => `String(x)
  | Renamed(x, n) => `List([`String(x), `Int(n)]);

let t_of_yojson: Yojson.Safe.t => t =
  fun
  | `String(x) => Written(x)
  | `List([`String(x), `Int(n)]) => Renamed(x, n)
  | json =>
    raise(
      Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error(
        Failure("TyVar.t_of_yojson"),
        json,
      ),
    );
