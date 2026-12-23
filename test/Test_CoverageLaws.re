open Language;
open Poly;

/* Laws of `Coverage.check` on random matches over small types, whose values
   can be listed. An arm can hold, at any depth, a pattern of another type, as
   one ascribed `?` does. Each law asks a matcher written here, so coverage is
   not its own judge. */

module C = Coverage.Constraint;

[@deriving show({ with_path: false })]
type ty =
  | Bool
  | Int
  | SInt
  | Nat
  | String
  | Sum(list((string, option(ty))))
  | List(ty)
  | Tuple(list(ty));

let void = Sum([]);

let rec to_typ = (ty: ty): Typ.t => {
  IdTagged.FreshGrammar.Typ.(
    switch (ty) {
    | Bool => bool()
    | Int => int()
    | SInt => sint()
    | Nat => nat()
    | String => string()
    | Sum(variants) =>
      sum(
        List.map(variants, ~f=((ctr, arg)) =>
          ConstructorMap.Variant(
            ctr,
            ConstructorMap.empty_variant_ann,
            Option.map(arg, ~f=to_typ),
          )
        ),
      )
    | List(ty) => list(to_typ(ty))
    | Tuple(tys) => prod(List.map(tys, ~f=to_typ))
    }
  );
};

let rec has_void = (ty: ty): bool =>
  switch (ty) {
  | Bool
  | Int
  | SInt
  | Nat
  | String => false
  | Sum([]) => true
  | Sum(variants) =>
    List.exists(variants, ~f=((_, arg)) => Option.exists(arg, ~f=has_void))
  | List(ty) => has_void(ty)
  | Tuple(tys) => List.exists(tys, ~f=has_void)
  };

let big = n => C.BigInt(Bigint.of_int(n));

let product = (choices: list(list('a))): list(list('a)) =>
  List.fold_right(choices, ~init=[[]], ~f=(heads, tails) =>
    List.concat_map(heads, ~f=head =>
      List.map(tails, ~f=tail => [head, ...tail])
    )
  );

/* The values of [ty], as constraints without `Truth` or `Hole`. Of an infinite
   type, enough of them that each example made from the patterns of [gen_pat]
   stands for one. */
let rec values = (ty: ty): list(C.t) =>
  switch (ty) {
  | Bool => [C.true_, C.false_]
  | Int => List.map([(-1), 0, 1, 2, 3], ~f=big)
  | SInt => List.map([(-1), 0, 1, 2, 3], ~f=n => C.SInt(n))
  | Nat => List.map([0, 1, 2, 3], ~f=big)
  | String => List.map(["", "*", "**"], ~f=s => C.String(s))
  | Sum(variants) =>
    List.concat_map(variants, ~f=((ctr, arg)) =>
      switch (arg) {
      | None => [C.Ap(ctr, None)]
      | Some(ty) => List.map(values(ty), ~f=v => C.Ap(ctr, Some(v)))
      }
    )
  | List(ty) =>
    let elts = values(ty);
    List.concat_map([0, 1, 2, 3], ~f=n =>
      product(List.init(n, ~f=_ => elts))
      |> List.map(~f=List.fold_right(~f=C.cons, ~init=C.nil))
    );
  | Tuple(tys) =>
    product(List.map(tys, ~f=values)) |> List.map(~f=vs => C.Tuple(vs))
  };

let rec has_hole = (p: C.t): bool =>
  switch (p) {
  | Hole(_) => true
  | Tuple(ps) => List.exists(ps, ~f=has_hole)
  | Ap(_, Some(p)) => has_hole(p)
  | Truth
  | BigInt(_)
  | SInt(_)
  | Float(_)
  | String(_)
  | Ap(_, None) => false
  };

/* Whether some filling of the holes of [p] matches [v] */
let rec matches = (p: C.t, v: C.t): bool =>
  switch (p, v) {
  | (Truth | Hole(_), _) => true
  | (BigInt(m), BigInt(n)) => Bigint.equal(m, n)
  | (SInt(m), SInt(n)) => m == n
  | (Float(x), Float(y)) => Util.FloatUtil.same(x, y)
  | (String(s), String(t)) => s == t
  | (Ap(c, None), Ap(d, None)) => c == d
  | (Ap(c, Some(p)), Ap(d, Some(v))) => c == d && matches(p, v)
  | (Tuple(ps), Tuple(vs)) =>
    List.length(ps) == List.length(vs)
    && List.for_all2_exn(ps, vs, ~f=matches)
  /* Whatever a value is, a pattern of another form does not match it. */
  | (BigInt(_) | SInt(_) | Float(_) | String(_) | Ap(_) | Tuple(_), _) =>
    false
  };

/* An example, as the constraint its pattern stands for */
let rec of_example = (p: Pat.t): C.t =>
  switch (p.term) {
  | Wild => Truth
  | Atom(Int(n) | Nat(n)) => BigInt(n)
  | Atom(SInt(n)) => SInt(n)
  | Atom(Float(x)) => Float(x)
  | Atom(String(s)) => String(s)
  | Atom(Bool(b)) => b ? C.true_ : C.false_
  | Constructor(c, _) => Ap(c, None)
  | Ap({ term: Constructor(c, _), _ }, arg) =>
    Ap(c, Some(of_example(arg)))
  | Tuple(ps) => Tuple(List.map(ps, ~f=of_example))
  | Cons(hd, tl) => C.cons(of_example(hd), of_example(tl))
  | ListLit(ps) =>
    List.fold_right(ps, ~init=C.nil, ~f=(p, tl) =>
      C.cons(of_example(p), tl)
    )
  | Ap(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | ExplicitNonlabel
  | Var(_)
  | Label(_)
  | TupLabel(_)
  | Parens(_)
  | Projector(_)
  | Asc(_) => failwith("not a form examples have: " ++ Pat.show(p))
  };

let small_types: list(ty) = [
  Bool,
  Int,
  SInt,
  Nat,
  String,
  void,
  Sum([("A", None), ("B", None), ("C", None)]),
  Sum([("A", Some(Bool)), ("B", None)]),
  Tuple([Bool, Bool]),
  List(Bool),
];

let gen_type: QCheck.Gen.t(ty) =
  QCheck.Gen.(
    oneof_weighted([
      (1, oneof_list(small_types)),
      (
        4,
        map(
          tys => Tuple(tys),
          list_size(int_range(2, 3), oneof_list(small_types)),
        ),
      ),
    ])
  );

let rec gen_pat = (~allow_foreign=true, ty: ty): QCheck.Gen.t(C.t) =>
  QCheck.Gen.(
    oneof_weighted(
      [
        (3, return(C.Truth)),
        (1, return(C.Hole(None))),
        (6, gen_own_pat(~allow_foreign, ty)),
      ]
      @ (
        allow_foreign
          ? [(1, oneof_list(small_types) >>= gen_own_pat(~allow_foreign))]
          : []
      ),
    )
  )
/* A pattern with a constructor of [ty], if it has any */
and gen_own_pat = (~allow_foreign=true, ty: ty): QCheck.Gen.t(C.t) => {
  open QCheck.Gen;
  let tuple = tys =>
    map(
      ps => C.Tuple(ps),
      flatten_list(List.map(tys, ~f=gen_pat(~allow_foreign))),
    );
  switch (ty) {
  | Bool => oneof_list([C.true_, C.false_])
  | Int => map(big, int_range(-1, 1))
  | SInt => map(n => C.SInt(n), int_range(-1, 1))
  | Nat => map(big, int_range(0, 1))
  | String => map(s => C.String(s), oneof_list(["", "*"]))
  | Sum([]) => return(C.Truth)
  | Sum(variants) =>
    oneof_list(variants)
    >>= (
      ((ctr, arg)) =>
        switch (arg) {
        | None => return(C.Ap(ctr, None))
        | Some(ty) =>
          map(p => C.Ap(ctr, Some(p)), gen_pat(~allow_foreign, ty))
        }
    )
  | List(ty) =>
    /* at most two elements long, as `values` has lists of three */
    let tail = oneof_list([C.nil, C.Truth]);
    let cons = tail => map2(C.cons, gen_pat(~allow_foreign, ty), tail);
    oneof([return(C.nil), cons(tail), cons(cons(tail))]);
  | Tuple(tys) => tuple(tys)
  };
};

let make_arb_match = (~allow_foreign) =>
  QCheck.make(
    ~print=
      ((ty, arms)) =>
        show_ty(ty)
        ++ "\n"
        ++ String.concat(~sep="\n", List.map(arms, ~f=C.show)),
    ~shrink=
      ((ty, arms)) =>
        QCheck.Iter.map(arms => (ty, arms), QCheck.Shrink.list(arms)),
    QCheck.Gen.(
      gen_type
      >>= (
        ty =>
          map(
            arms => (ty, arms),
            list_size(int_range(1, 6), gen_pat(~allow_foreign, ty)),
          )
      )
    ),
  );

let arb_match: QCheck.arbitrary((ty, list(C.t))) =
  make_arb_match(~allow_foreign=true);

let arb_typed_match: QCheck.arbitrary((ty, list(C.t))) =
  make_arb_match(~allow_foreign=false);

let check = ((ty, arms)) => Coverage.check(arms, to_typ(ty));

let covered = (arms: list(C.t), v: C.t): bool =>
  List.exists(arms, ~f=matches(_, v));

/* Whether an arm matches [v] however the holes are filled: one with a hole does
   not, as the hole may be filled with a pattern that matches nothing in [v]. */
let surely_covered = (arms: list(C.t), v: C.t): bool =>
  List.exists(arms, ~f=arm => !has_hole(arm) && matches(arm, v));

let law = (~arb=arb_match, name, holds) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(~name, ~count=3000, arb, holds),
  );

let tests = (
  "Pattern Coverage Laws",
  [
    law("A match called complete has an arm for every value", ((ty, arms)) =>
      switch (check((ty, arms)).exhaustiveness) {
      | Exhaustive => List.for_all(values(ty), ~f=covered(arms))
      | Inexhaustive(_) => true
      }
    ),
    /* An example with `_` can also stand for values that have an arm, as
       `(_, false)` does for the arms `(true, _)` and `(_, true)`. A type with
       an empty part is left out: a match can be told it lacks a case there
       that has no values. */
    law(
      "A missing-case example stands for a value without an arm",
      ((ty, arms)) =>
      switch (check((ty, arms)).exhaustiveness) {
      | Exhaustive => true
      | Inexhaustive(Pat(example)) =>
        let example = of_example(example);
        has_void(ty)
        || List.exists(values(ty), ~f=v =>
             matches(example, v) && !covered(arms, v)
           );
      | Inexhaustive(_) => false
      }
    ),
    law(
      "Every value of an arm marked redundant has an earlier arm, however holes are filled",
      ((ty, arms)) =>
      List.for_all(
        check((ty, arms)).redundant_rows,
        ~f=idx => {
          let earlier = List.take(arms, idx);
          let arm = List.nth_exn(arms, idx);
          List.for_all(values(ty), ~f=v =>
            !matches(arm, v) || surely_covered(earlier, v)
          );
        },
      )
    ),
    law(
      "An arm that repeats an earlier one is marked redundant", ((ty, arms)) => {
      let redundant_rows = check((ty, arms)).redundant_rows;
      List.for_alli(arms, ~f=(idx, arm) =>
        has_hole(arm)
        || !List.mem(List.take(arms, idx), arm, ~equal=(==))
        || List.mem(redundant_rows, idx, ~equal=Int.equal)
      );
    }),
    law(
      ~arb=arb_typed_match,
      "Redundancy with holes matches checking each arm against earlier complete arms",
      ((ty, arms)) => {
        let sort = List.sort(~compare=Int.compare);
        let expected =
          List.filter_mapi(
            arms,
            ~f=(idx, arm) => {
              let complete_before =
                List.take(arms, idx) |> List.filter(~f=a => !has_hole(a));
              let res =
                Coverage.check(complete_before @ [arm], to_typ(ty)).
                  redundant_rows;
              List.mem(res, List.length(complete_before), ~equal=Int.equal)
                ? Some(idx) : None;
            },
          );
        List.equal(
          Int.equal,
          sort(check((ty, arms)).redundant_rows),
          expected,
        );
      },
    ),
  ],
);
