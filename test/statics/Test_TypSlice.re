/* Type slices as gapped types: lattice laws over random slices, and hand cases. */

open Alcotest;
open Language;

let gapped = (s: string): Typ.t =>
  TypGap.unparen @@
  Typ.map_term(
    ~f_typ=
      (continue, t) =>
        switch (Typ.term_of(t)) {
        | Unknown(Hole(EmptyHole)) => TypGap.gap
        | _ => continue(t)
        },
    Test_Slicing_Prelude.parse_typ(s),
  );

let typ =
  testable(Fmt.of_to_string(Typ.pretty_print), (a, b) =>
    TypGap.equal(a, b)
  );

let ctx_with = (aliases: list((string, string))): Ctx.t =>
  List.fold_left(aliases, ~init=Ctx.empty, ~f=(ctx, (name, def)) =>
    Ctx.extend_alias(ctx, TyVar.of_written(name), Id.mk(), gapped(def))
  );

let join = (ctx, a, b) =>
  switch (TypGap.slice_join(ctx, a, b)) {
  | Some(j) => j
  | None =>
    fail(
      "join failed: " ++ Typ.pretty_print(a) ++ " ⊔ " ++ Typ.pretty_print(b),
    )
  };

let meet = TypGap.slice_meet;
let diff = TypGap.slice_diff;

let base_types = [
  "Int",
  "[Int]",
  "Int -> Bool",
  "(Int, Bool)",
  "(Int -> [Bool], (String, Float))",
  "[(Int, Bool)] -> (Int -> Int)",
  "(a = Int, b = Bool)",
  "(a = [Int], b = (Int -> Bool), c = String)",
  "+ A(Int) + B",
  "+ A((Int, Bool)) + B([Int]) + C",
  "poly a -> a -> [a]",
  "poly a -> (a, Int) -> + L(a) + R(Bool)",
  "[[Int -> Bool]] -> (Bool, [String])",
];

let random_slice = (rs, ty: Typ.t): Typ.t =>
  List.fold_left(TypGap.subterm_paths(ty), ~init=ty, ~f=(acc, path) =>
    Stdlib.Random.State.int(rs, 3) == 0
      ? switch (TypGap.subterm_paths(acc)) {
        | paths when List.mem(paths, path, ~equal=Poly.equal) =>
          TypGap.gap_at(acc, path)
        | _ => acc
        }
      : acc
  )
  |> (s => Stdlib.Random.State.int(rs, 8) == 0 ? TypGap.gap : s);

let law_cases = TypedGen.scaled_count("TYPSLICE_CASES", 200);

let law = (name, f) =>
  test_case(
    name,
    `Quick,
    () => {
      let rs = Stdlib.Random.State.make([|TypedGen.seed|]);
      List.iter(
        base_types,
        ~f=src => {
          let t = gapped(src);
          for (_ in 1 to law_cases / List.length(base_types)) {
            let a = random_slice(rs, t);
            let b = random_slice(rs, t);
            let c = random_slice(rs, t);
            f(Ctx.empty, t, a, b, c);
          };
        },
      );
    },
  );

let law_tests = [
  law("join commutative", (ctx, _, a, b, _) =>
    check(typ, "a ⊔ b", join(ctx, a, b), join(ctx, b, a))
  ),
  law("join associative", (ctx, _, a, b, c) =>
    check(
      typ,
      "(a ⊔ b) ⊔ c",
      join(ctx, join(ctx, a, b), c),
      join(ctx, a, join(ctx, b, c)),
    )
  ),
  law("join idempotent", (ctx, _, a, _, _) =>
    check(typ, "a ⊔ a", a, join(ctx, a, a))
  ),
  law("meet commutative", (ctx, _, a, b, _) =>
    check(typ, "a ⊓ b", meet(ctx, a, b), meet(ctx, b, a))
  ),
  law("meet associative", (ctx, _, a, b, c) =>
    check(
      typ,
      "(a ⊓ b) ⊓ c",
      meet(ctx, meet(ctx, a, b), c),
      meet(ctx, a, meet(ctx, b, c)),
    )
  ),
  law("meet idempotent", (ctx, _, a, _, _) =>
    check(typ, "a ⊓ a", a, meet(ctx, a, a))
  ),
  law("absorption", (ctx, _, a, b, _) => {
    check(typ, "a ⊔ (a ⊓ b)", a, join(ctx, a, meet(ctx, a, b)));
    check(typ, "a ⊓ (a ⊔ b)", a, meet(ctx, a, join(ctx, a, b)));
  }),
  law("diff below", (ctx, _, a, b, _) =>
    check(bool, "a − b ≤ a", true, TypGap.leq(ctx, diff(ctx, a, b), a))
  ),
  law("diff and meet recover", (ctx, _, a, b, _) =>
    check(
      typ,
      "(a − b) ⊔ (a ⊓ b)",
      a,
      join(ctx, diff(ctx, a, b), meet(ctx, a, b)),
    )
  ),
  law("whole is top", (ctx, t, a, _, _) => {
    check(typ, "a ⊔ T", t, join(ctx, a, t));
    check(typ, "a ⊓ T", a, meet(ctx, a, t));
  }),
  law("diff by gap", (ctx, _, a, _, _) =>
    check(typ, "a − □", a, diff(ctx, a, TypGap.gap))
  ),
  law("diff by self", (ctx, _, a, _, _) =>
    check(typ, "a − a", TypGap.gap, diff(ctx, a, a))
  ),
];

let case = (name, f) => test_case(name, `Quick, f);

let hand_tests = [
  case("spine and gap positions", () => {
    let t = gapped("(Int -> [Bool], String)");
    check(
      typ,
      "spine to Bool",
      gapped("(? -> [Bool], ?)"),
      TypGap.spine_to(t, [1, 1, 0]),
    );
    check(
      typ,
      "gap at list",
      gapped("(Int -> ?, String)"),
      TypGap.gap_at(t, [1, 1]),
    );
    check(int, "positions", 5, List.length(TypGap.subterm_paths(t)));
  }),
  case("folded alias against its unfolding", () => {
    let ctx = ctx_with([("P", "(Int, Bool)")]);
    let folded = gapped("P");
    check(
      typ,
      "P ⊔ (Int, ?)",
      folded,
      join(ctx, folded, gapped("(Int, ?)")),
    );
    check(
      typ,
      "P ⊓ (Int, ?)",
      gapped("(Int, ?)"),
      meet(ctx, folded, gapped("(Int, ?)")),
    );
    check(
      typ,
      "P − (Int, ?)",
      gapped("(?, Bool)"),
      diff(ctx, folded, gapped("(Int, ?)")),
    );
    check(
      typ,
      "P ⊔ (Int, Bool)",
      folded,
      join(ctx, gapped("(Int, Bool)"), folded),
    );
  }),
  case("partial minus folded alias", () => {
    let ctx = ctx_with([("P", "(Int, Bool)")]);
    check(
      typ,
      "(Int, ?) − P",
      TypGap.gap,
      diff(ctx, gapped("(Int, ?)"), gapped("P")),
    );
  }),
  case("rec folds back", () => {
    let t = gapped("rec L -> + Nil + Cons((Int, L))");
    let unrolled_part = gapped("+ Nil + Cons((Int, ?))");
    check(typ, "rec ⊔ partial", t, join(Ctx.empty, t, unrolled_part));
    check(typ, "rec ⊓ rec", t, meet(Ctx.empty, t, t));
    check(typ, "rec − rec", TypGap.gap, diff(Ctx.empty, t, t));
  }),
  case("labels by name", () => {
    let a = gapped("(a = Int, b = ?)");
    let b = gapped("(a = ?, b = Bool)");
    check(
      typ,
      "join",
      gapped("(a = Int, b = Bool)"),
      join(Ctx.empty, a, b),
    );
    check(typ, "meet", gapped("(a = ?, b = ?)"), meet(Ctx.empty, a, b));
  }),
  case("open sum rows", () => {
    let whole = gapped("+ A(Int) + B + C");
    let part = TypGap.spine_to(whole, [1]);
    check(bool, "spine keeps A", true, TypGap.leq(Ctx.empty, part, whole));
    check(typ, "whole ⊔ part", whole, join(Ctx.empty, whole, part));
    let rest = diff(Ctx.empty, whole, part);
    check(typ, "rest ⊔ part", whole, join(Ctx.empty, rest, part));
    check(
      bool,
      "rest ⊓ part below part",
      true,
      TypGap.leq(Ctx.empty, meet(Ctx.empty, rest, part), part),
    );
  }),
  case("poly binders rename", () => {
    let a = gapped("poly a -> a -> ?");
    let b = gapped("poly b -> ? -> b");
    check(typ, "join", gapped("poly c -> c -> c"), join(Ctx.empty, a, b));
    check(typ, "meet", gapped("poly c -> ? -> ?"), meet(Ctx.empty, a, b));
  }),
  case("parameterised alias at different arguments", () => {
    let ctx = Test_Slicing_Prelude.prelude_ctx("type T(a) = [a] in");
    let applied = src => Typ.resolve_vars(ctx, gapped(src));
    let t_int = applied("T(Int)");
    check(typ, "T(Int) ⊔ [Int]", t_int, join(ctx, t_int, gapped("[Int]")));
    check(
      typ,
      "T(Int) ⊓ [?]",
      gapped("[?]"),
      meet(ctx, t_int, gapped("[?]")),
    );
    check(
      bool,
      "T(Int) and T(Bool) do not merge",
      true,
      Option.is_none(TypGap.slice_join(ctx, t_int, applied("T(Bool)"))),
    );
  }),
  case("gap is not a hole", () => {
    let hole = Test_Slicing_Prelude.parse_typ("?");
    check(bool, "hole is not gap", false, TypGap.is_gap(hole));
    check(bool, "gap is gap", true, TypGap.is_gap(TypGap.gap));
    check(typ, "hole − gap", hole, diff(Ctx.empty, hole, TypGap.gap));
    check(typ, "hole ⊔ gap", hole, join(Ctx.empty, TypGap.gap, hole));
  }),
  case("matched types of a gap are gaps", () => {
    let g = TypGap.gap;
    let (d, c) = MatchedTyp.arrow_tolerant(Ctx.empty, g);
    check(bool, "arrow", true, TypGap.is_gap(d) && TypGap.is_gap(c));
    check(
      bool,
      "list",
      true,
      TypGap.is_gap(MatchedTyp.list_tolerant(Ctx.empty, g)),
    );
    check(
      bool,
      "poly",
      true,
      TypGap.is_gap(snd(MatchedTyp.poly_pair_tolerant(Ctx.empty, g))),
    );
    check(
      bool,
      "args",
      true,
      switch (MatchedTyp.args(Ctx.empty, g, 3)) {
      | Ok(tys) =>
        List.length(tys) == 3 && List.for_all(tys, ~f=TypGap.is_gap_entry)
      | Error(_) => false
      },
    );
    let (d, c) = MatchedTyp.arrow_tolerant(Ctx.empty, gapped("? -> Int"));
    check(bool, "partial arrow domain", true, TypGap.is_gap(d));
    check(typ, "partial arrow codomain", gapped("Int"), c);
  }),
];

let tests = ("TypSlice", law_tests @ hand_tests);
