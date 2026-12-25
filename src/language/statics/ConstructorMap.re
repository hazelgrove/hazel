open Util.OptUtil.Syntax;
open Util;

/* Secondary runs type - duplicated here from IdTagged to avoid dependency cycle.
   Stores (before, after) pairs for round-tripping whitespace/comments. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type secondary_runs = (list(Secondary.t), list(Secondary.t));

let empty_secondary: secondary_runs = ([], []);

/* Annotation for variants - stores ids and secondary for round-tripping. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type variant_ann = {
  ids: list(Id.t),
  secondary: secondary_runs,
};

let empty_variant_ann: variant_ann = {
  ids: [],
  secondary: empty_secondary,
};
let mk_variant_ann = (~ids, ~secondary=empty_secondary, ()): variant_ann => {
  ids,
  secondary,
};

/* Variant now stores full annotation to preserve secondary for round-tripping.
   Previously stored only list(Id.t), losing whitespace information. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type variant('a) =
  | Variant(Constructor.t, variant_ann, option('a))
  | BadEntry('a);

[@deriving (show({ with_path: false }), sexp, yojson)]
type t('a) = list(variant('a));

let equal_constructor =
    (eq: ('a, 'a) => bool, x: variant('a), y: variant('a)): bool =>
  switch (x, y) {
  | (Variant(ctr1, _, Some(x1)), Variant(ctr2, _, Some(y1))) =>
    Constructor.equal(ctr1, ctr2) && eq(x1, y1)
  | (Variant(ctr1, _, None), Variant(ctr2, _, None)) =>
    Constructor.equal(ctr1, ctr2)
  | (BadEntry(x), BadEntry(y)) => eq(x, y)
  | (Variant(_), Variant(_))
  | (BadEntry(_), Variant(_))
  | (Variant(_), BadEntry(_)) => false
  };

[@deriving (show({ with_path: false }), sexp, yojson)]
type ordered('a) = t('a);

let equal_ordered = eq => List.equal(equal_constructor(eq));

let is_empty = (x: t('a)): bool =>
  List.for_all(
    ~f=
      fun
      | Variant(_, _, _) => false
      | BadEntry(_) => true,
    x,
  );

let same_constructor =
    (eq: ('a, 'a) => bool, x: variant('a), y: variant('a)): bool =>
  switch (x, y) {
  | (Variant(ctr1, _, _), Variant(ctr2, _, _)) =>
    Constructor.equal(ctr1, ctr2)
  | (BadEntry(x), BadEntry(y)) => eq(x, y)
  | (BadEntry(_), Variant(_))
  | (Variant(_), BadEntry(_)) => false
  };

let has_bad_entry = (x: t('a)): bool =>
  List.exists(
    ~f=
      fun
      | BadEntry(_) => true
      | Variant(_) => false,
    x,
  );

let has_good_entry = (x: t('a)): bool =>
  List.exists(
    ~f=
      fun
      | BadEntry(_) => false
      | Variant(_) => true,
    x,
  );

let free_variables = (f, m) =>
  List.concat_map(
    m,
    ~f=
      fun
      | Variant(_, _, Some(value))
      | BadEntry(value) => f(value)
      | Variant(_, _, None) => [],
  );

/* computes all three regions of a venn diagram of two sets represented as lists */
let venn_regions =
    (f: ('a, 'a) => bool, xs: list('a), ys: list('a))
    : (list(('a, 'a)), list('a), list('a)) => {
  let rec go = (xs, ys, seen_xs, acc, left, right) =>
    switch (xs) {
    | [] => (acc |> List.rev, left |> List.rev, List.rev_append(right, ys))
    | [x, ...xs] =>
      switch (List.partition_tf(ys, ~f=f(x, _))) {
      | ([], _) =>
        switch (List.partition_tf(seen_xs, ~f=f(x, _))) {
        | ([], _) => go(xs, ys, [x, ...seen_xs], acc, [x, ...left], right)
        | (_, _) => go(xs, ys, seen_xs, acc, left, right)
        }
      | ([y, ..._], ys') =>
        go(xs, ys', [x, ...seen_xs], [(x, y), ...acc], left, right)
      }
    };
  go(xs, ys, [], [], [], []);
};

let meet_entry =
    (meet: ('a, 'a) => option('a), (x: variant('a), y: variant('a)))
    : option(variant('a)) =>
  switch (x, y) {
  | (Variant(ctr1, ids1, Some(value1)), Variant(ctr2, _, Some(value2)))
      when Constructor.equal(ctr1, ctr2) =>
    let+ value = meet(value1, value2);
    Variant(ctr1, ids1, Some(value));
  | (Variant(ctr1, ids1, None), Variant(ctr2, _, None))
      when Constructor.equal(ctr1, ctr2) =>
    Some(Variant(ctr1, ids1, None))
  | (BadEntry(x), BadEntry(_)) => Some(BadEntry(x))
  /* Different constructors (the guards above failed), an arity mismatch, or
     a good entry against a bad one. */
  | (Variant(_, _, Some(_)), Variant(_, _, Some(_)))
  | (Variant(_, _, None), Variant(_, _, None))
  | (Variant(_, _, Some(_)), Variant(_, _, None) | BadEntry(_))
  | (Variant(_, _, None), Variant(_, _, Some(_)) | BadEntry(_))
  | (BadEntry(_), Variant(_, _, Some(_)) | Variant(_, _, None)) => None
  };

let has_payload = ((x, _): (variant('a), variant('a))): bool =>
  switch (x) {
  | Variant(_, _, Some(_)) => true
  | Variant(_, _, None)
  | BadEntry(_) => false
  };

/* The pairs that two sums share, each with its place, in an order that does not
   depend on theirs: those with the smallest payloads first. */
let smallest_first = (~size: 'a => int, pairs) => {
  let placed = List.mapi(pairs, ~f=(place, pair) => (place, pair));
  if (List.count(pairs, ~f=has_payload) < 2) {
    placed;
  } else {
    let key = entry =>
      switch (entry) {
      | Variant(ctr, _, Some(payload)) => (size(payload), ctr)
      | Variant(ctr, _, None) => (0, ctr)
      | BadEntry(_) => (0, "")
      };
    List.map(
      placed,
      ~f=((_, (x, y)) as pair) => {
        let (size, ctr) = key(x);
        ((size + fst(key(y)), ctr), pair);
      },
    )
    |> List.stable_sort(~compare=((a, _), (b, _)) =>
         Tuple2.compare(~cmp1=Int.compare, ~cmp2=String.compare, a, b)
       )
    |> List.map(~f=snd);
  };
};

let meet =
    (
      ~size: 'a => int,
      eq: ('a, 'a) => bool,
      meet: ('a, 'a) => option('a),
      m1: t('a),
      m2: t('a),
    )
    : option(t('a)) => {
  let (inter, left, right) = venn_regions(same_constructor(eq), m1, m2);
  /* The constructors are compared before any payload: they decide most
     mismatches, and to meet the payloads of two recursive types is to
     unfold them. First, that each has a payload on both sides or on
     neither; then the entries only one side has. */
  let* _ = OptUtil.traverse(meet_entry((value, _) => Some(value)), inter);
  let* unmatched =
    switch (
      has_good_entry(left),
      has_bad_entry(m1),
      has_good_entry(right),
      has_bad_entry(m2),
    ) {
    | (_, true, _, true) => Some(left @ right)
    | (false, true, _, _) => Some(right)
    | (_, _, false, true) => Some(left)
    | _ when List.is_empty(left) && List.is_empty(right) => Some([])
    | _ => None
    };
  /* Then the payloads, up to the first without a meet. A small one tells soon
     what a recursive one may tell only after many calls, or not before the meet
     gives up. */
  let+ entries =
    OptUtil.fold_left_opt(
      (entries, (place, pair)) => {
        let+ entry = meet_entry(meet, pair);
        [(place, entry), ...entries];
      },
      smallest_first(~size, inter),
      [],
    );
  let in_place =
    List.sort(entries, ~compare=((a, _), (b, _)) => Int.compare(a, b));
  List.map(in_place, ~f=snd) @ unmatched;
};

let match_synswitch =
    (
      match_synswitch: ('a, 'a) => 'a,
      eq: ('a, 'a) => bool,
      m1: t('a),
      m2: t('a),
    )
    : t('a) => {
  let (inter, left, _) = venn_regions(same_constructor(eq), m1, m2);
  let inter' =
    List.map(
      ~f=
        fun
        | (Variant(ctr, ids, Some(value1)), Variant(_, _, Some(value2))) =>
          Variant(ctr, ids, Some(match_synswitch(value1, value2)))
        | (Variant(_, _, Some(_)) as v, Variant(_, _, None) | BadEntry(_))
        | (
            (Variant(_, _, None) | BadEntry(_)) as v,
            Variant(_, _, Some(_)) | Variant(_, _, None) | BadEntry(_),
          ) => v,
      inter,
    );
  inter' @ left;
};

/* The pairs that venn_regions(same_constructor(_)) makes of two maps of the
   same constructors in the same order, or None for any other two maps. As
   there, only the first of several variants of one constructor counts. */
let pairs_in_order =
    (m1: t('a), m2: t('a)): option(list((variant('a), variant('a)))) => {
  let rec go = (m1, m2, seen, acc) =>
    switch (m1, m2) {
    | ([], []) => Some(List.rev(acc))
    | (
        [Variant(ctr1, _, _) as x, ...m1],
        [Variant(ctr2, _, _) as y, ...m2],
      ) =>
      if (!Constructor.equal(ctr1, ctr2)) {
        None;
      } else if (Set.mem(seen, ctr1)) {
        go(m1, m2, seen, acc);
      } else {
        go(m1, m2, Set.add(seen, ctr1), [(x, y), ...acc]);
      }
    | ([], [_, ..._])
    | ([_, ..._], [])
    | ([BadEntry(_), ..._], [Variant(_) | BadEntry(_), ..._])
    | ([Variant(_), ..._], [BadEntry(_), ..._]) => None
    };
  go(m1, m2, String.Set.empty, []);
};

let equal = (eq: ('a, 'a) => bool, m1: t('a), m2: t('a)) => {
  /* [PERF] Mostly the maps compared are two copies of one type. venn_regions
     looks for each constructor in the whole of the other map. */
  let (inter, left, right) =
    switch (pairs_in_order(m1, m2)) {
    | Some(pairs) => (pairs, [], [])
    | None => venn_regions(same_constructor(eq), m1, m2)
    };
  switch (left, right) {
  | ([], []) =>
    List.for_all(
      ~f=
        ((x, y)) =>
          switch (x, y) {
          | (Variant(_, _, Some(value1)), Variant(_, _, Some(value2))) =>
            eq(value1, value2)
          | (Variant(_, _, None), Variant(_, _, None)) => true
          | (BadEntry(x), BadEntry(y)) => eq(x, y)
          | (Variant(_, _, Some(_)), Variant(_, _, None) | BadEntry(_))
          | (Variant(_, _, None), Variant(_, _, Some(_)) | BadEntry(_))
          | (BadEntry(_), Variant(_, _, Some(_)) | Variant(_, _, None)) =>
            false
          },
      inter,
    )
  | ([_, ..._], _)
  | (_, [_, ..._]) => false
  };
};

let map_preserving = (type a, type b, f: a => b, m: t(a)): t(b) => {
  List.map(
    ~f=
      fun
      | Variant(ctr, args, Some(value)) =>
        Variant(ctr, args, Some(f(value)))
      | Variant(ctr, args, None) => Variant(ctr, args, None)
      | BadEntry(value) => BadEntry(f(value)),
    m,
  );
};

// TODO: maybe define a variant here instead of double option
let get_entry = (ctr, m) =>
  List.find_map(
    ~f=
      fun
      | Variant(ctr', _, value) when Constructor.equal(ctr, ctr') =>
        Some(value)
      | Variant(_)
      | BadEntry(_) => None,
    m,
  );

let refine = (refine: ('a, 'a) => 'a, ~ana: t('a), ~syn: t('a)): t('a) => {
  let refined =
    List.filter_map(
      ~f=
        fun
        | Variant(ctr, ann, Some(syn_arg)) as entry =>
          switch (get_entry(ctr, ana)) {
          | Some(Some(ana_arg)) =>
            Some(Variant(ctr, ann, Some(refine(ana_arg, syn_arg))))
          /* Without an argument on both sides, there is nothing to refine:
             the constructor itself is what conflicts. */
          | Some(None)
          | None => Some(entry)
          }
        | Variant(_, _, None) as entry => Some(entry)
        | BadEntry(_) => None,
      syn,
    );
  let only_ana =
    List.filter(
      ~f=
        fun
        | Variant(ctr, _, _) => Option.is_none(get_entry(ctr, syn))
        | BadEntry(_) => true,
      ana,
    );
  has_bad_entry(syn) ? refined @ only_ana : refined;
};
