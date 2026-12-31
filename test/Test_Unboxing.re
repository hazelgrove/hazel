open Alcotest;
open Language;

module F = IdTagged.FreshGrammar;

let exp = testable(Exp.pp, DHExp.fast_equal);

let unboxed_testable = (inner_testable: testable('a)) =>
  testable(
    Fmt.using(Unboxing.show_unboxed(pp(inner_testable)), Fmt.string),
    Unboxing.equal_unboxed(equal(inner_testable)),
  );

let big_int_testable =
  testable(Fmt.using(Bigint.to_string, Fmt.string), Bigint.equal);
let dhexp_typ = testable(Fmt.using(Exp.show, Fmt.string), Exp.fast_equal);
let typed_list =
  pair(
    list(dhexp_typ),
    testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal),
  );

let test_does_not_match = (name, type_testable, request, term) =>
  test_case(
    name,
    `Quick,
    () => {
      check(
        unboxed_testable(type_testable),
        "Should not match.",
        Unboxing.DoesNotMatch,
        Unboxing.unbox(request, term),
      );
      ();
    },
  );

let test_indet_match = (name, type_testable, request, term) =>
  test_case(
    name,
    `Quick,
    () => {
      check(
        unboxed_testable(type_testable),
        "Should indeterminately match.",
        Unboxing.IndetMatch,
        Unboxing.unbox(request, term),
      );
      ();
    },
  );

let test_matches = (name, type_testable, request, term, unboxed) =>
  test_case(
    name,
    `Quick,
    () => {
      check(
        unboxed_testable(type_testable),
        "Should match.",
        Unboxing.Matches(unboxed),
        Unboxing.unbox(request, term),
      );
      ();
    },
  );

/* The declared arity and the use are drawn together, so both invalid
   applications and unapplied functions reach the unboxer. */
let constructor_case = {
  open QCheck.Gen;
  let name = oneof_list(["A", "B"]);
  let shape =
    oneof_list([
      `Nullary,
      `Nullary_applied,
      `Arrow,
      `Arrow_ascribed,
      `Arrow_applied,
      `Poly,
      `Poly_ascribed,
      `Poly_applied,
    ]);
  pair(triple(name, name, shape), int_bound(100));
};

let constructor_use = (((name, _, shape), n)) => {
  open F;
  let sum = payload =>
    Typ.sum([
      ConstructorMap.Variant(name, ConstructorMap.empty_variant_ann, payload),
      ConstructorMap.Variant("Other", ConstructorMap.empty_variant_ann, None),
    ]);
  let ty =
    switch (shape) {
    | `Nullary
    | `Nullary_applied => sum(None)
    | `Arrow
    | `Arrow_ascribed
    | `Arrow_applied => Typ.arrow(Typ.int(), sum(Some(Typ.int())))
    | `Poly
    | `Poly_ascribed
    | `Poly_applied => Typ.poly(TPat.var("a"), sum(None))
    };
  let ctor = Exp.constructor(name, Some(Some(ty)));
  switch (shape) {
  | `Nullary
  | `Arrow
  | `Poly => ctor
  | `Arrow_ascribed
  | `Poly_ascribed => Exp.asc(ctor, ty)
  | `Nullary_applied
  | `Poly_applied
  | `Arrow_applied => Exp.ap(Forward, ctor, Exp.int(n))
  };
};

/* A constructor exposes exactly its declared data to patterns and to Variant. */
let agrees_with_arity = (((name, pat, shape), n) as case) => {
  open Unboxing;
  let expr = constructor_use(case);
  let same = String.equal(name, pat);
  let expect = (bare, applied, variant, finished) =>
    Poly.equal(unbox(SumNoArg(pat), expr), bare)
    && equal_unboxed(Exp.fast_equal, unbox(SumWithArg(pat), expr), applied)
    && equal_unboxed(
         ((x, a), (y, b)) =>
           String.equal(x, y) && Option.equal(Exp.fast_equal, a, b),
         unbox(Variant, expr),
         variant,
       )
    && Bool.equal(Ascriptions.is_finished(expr), finished)
    && Bool.equal(ValueChecker.is_value(expr), finished);
  switch (shape) {
  | `Nullary =>
    expect(
      same ? Matches() : DoesNotMatch,
      DoesNotMatch,
      Matches((name, None)),
      true,
    )
  | `Arrow_applied =>
    let arg = F.Exp.int(n);
    expect(
      DoesNotMatch,
      same ? Matches(arg) : DoesNotMatch,
      Matches((name, Some(arg))),
      true,
    );
  | `Nullary_applied
  | `Poly_applied => expect(IndetMatch, IndetMatch, IndetMatch, false)
  | `Arrow
  | `Poly
  | `Arrow_ascribed
  | `Poly_ascribed => expect(DoesNotMatch, DoesNotMatch, IndetMatch, true)
  };
};

let arity_law =
  QuickAndSlow.law(
    ~quick=40,
    ~count=200,
    "unboxing a constructor agrees with its arity and cast",
    QCheck.make(
      ~print=
        (((name, pat, _), _) as case) =>
          name
          ++ " against "
          ++ pat
          ++ ": "
          ++ Exp.show(constructor_use(case)),
      constructor_case,
    ),
    agrees_with_arity,
  );

open IdTagged.FreshGrammar;
let examples =
  Unboxing.(
    Exp.[
      // ListLit requests
      test_matches(
        "ListLit to ListLit",
        typed_list,
        ListLit,
        list_lit(~ty=Typ.int(), [1, 2, 3] |> List.map(~f=int)),
        ([1, 2, 3] |> List.map(~f=int), Typ.int()),
      ),
      test_does_not_match(
        "ListLit to ListLitn, incorrect length",
        list(dhexp_typ),
        ListLitn(2),
        list_lit(~ty=Typ.unknown(Internal), [1, 2, 3] |> List.map(~f=int)),
      ),
      test_indet_match(
        "Cons to ListLit",
        typed_list,
        ListLit,
        cons(
          ~ty=Typ.unknown(Internal),
          1 |> int,
          cons(~ty=Typ.unknown(Internal), 2 |> int, empty_hole()),
        ),
      ),
      test_indet_match(
        "Ascribed Hole to ListLit",
        typed_list,
        ListLit,
        asc(empty_hole(), Typ.(list(empty_hole()))),
      ),
      // ListLitn requests
      test_matches(
        "ListLit to ListLitn, correct length",
        list(dhexp_typ),
        ListLitn(3),
        list_lit(~ty=Typ.unknown(Internal), [1, 2, 3] |> List.map(~f=int)),
        [1, 2, 3] |> List.map(~f=int),
      ),
      test_indet_match(
        "Cons to ListLitn, length > cons: indet match",
        list(dhexp_typ),
        ListLitn(3),
        cons(
          ~ty=Typ.unknown(Internal),
          1 |> int,
          cons(~ty=Typ.unknown(Internal), 2 |> int, empty_hole()),
        ),
      ),
      test_does_not_match(
        "Cons to ListLitn, length < cons: does not match",
        list(dhexp_typ),
        ListLitn(1),
        cons(
          ~ty=Typ.unknown(Internal),
          1 |> int,
          cons(~ty=Typ.unknown(Internal), 2 |> int, empty_hole()),
        ),
      ),
      test_matches(
        "ListLitn to Cons, correct length",
        list(dhexp_typ),
        ListLitn(3),
        cons(
          ~ty=Typ.unknown(Internal),
          1 |> int,
          list_lit(~ty=Typ.unknown(Internal), [int(2), int(3)]),
        ),
        [1, 2, 3] |> List.map(~f=int),
      ),
      test_indet_match(
        "Ascribed Hole to ListLitn",
        list(dhexp_typ),
        ListLitn(0),
        asc(empty_hole(), Typ.(list(empty_hole()))),
      ),
      // Cons requests
      test_matches(
        "ListLit to Cons: empty tail",
        pair(dhexp_typ, dhexp_typ),
        Cons,
        list_lit(~ty=Typ.unknown(Internal), [1] |> List.map(~f=int)),
        (1 |> int, list_lit(~ty=Typ.unknown(Internal), [])),
      ),
      test_matches(
        "ListLit to Cons: non-empty tail",
        pair(dhexp_typ, dhexp_typ),
        Cons,
        list_lit(~ty=Typ.unknown(Internal), [1, 2, 3] |> List.map(~f=int)),
        (
          1 |> int,
          list_lit(~ty=Typ.unknown(Internal), [2, 3] |> List.map(~f=int)),
        ),
      ),
      test_does_not_match(
        "EmptyList to Cons",
        pair(dhexp_typ, dhexp_typ),
        Cons,
        list_lit(~ty=Typ.unknown(Internal), []),
      ),
      test_matches(
        "Cons to Cons",
        pair(dhexp_typ, dhexp_typ),
        Cons,
        cons(
          ~ty=Typ.unknown(Internal),
          1 |> int,
          cons(~ty=Typ.unknown(Internal), 2 |> int, empty_hole()),
        ),
        (1 |> int, cons(~ty=Typ.unknown(Internal), 2 |> int, empty_hole())),
      ),
      test_indet_match(
        "Ascribed Hole to Cons",
        pair(dhexp_typ, dhexp_typ),
        Cons,
        asc(empty_hole(), Typ.(list(empty_hole()))),
      ),
      test_case("Unboxing integer", `Quick, () => {
        check(
          unboxed_testable(big_int_testable),
          "8",
          Matches(Bigint.of_int(8)),
          unbox(Atom(Int), F.Exp.int(8)),
        )
      }),
      /* Tuple(n) is positional: statics rejects labeled entries there */
      test_indet_match(
        "Labeled entries do not unbox positionally",
        list(dhexp_typ),
        Tuple(2),
        F.Exp.(
          tuple_entries([labeled("a", int(1)), labeled("b", int(2))])
        ),
      ),
      test_indet_match(
        "An unknown label does not unbox positionally",
        list(dhexp_typ),
        Tuple(2),
        F.Exp.(
          tuple_entries([
            labeled'(F.Label.empty_hole(), int(1)),
            Unlabeled(int(2)),
          ])
        ),
      ),
      test_case("Unlabeled entries unbox positionally", `Quick, () =>
        check(
          unboxed_testable(list(dhexp_typ)),
          "both values",
          Matches([F.Exp.int(1), F.Exp.int(2)]),
          unbox(Tuple(2), F.Exp.tuple([F.Exp.int(1), F.Exp.int(2)])),
        )
      ),
      test_case(
        "Pivot request",
        `Quick,
        () => {
          let actual =
            unbox(
              TupleElementPivot("a"),
              F.Exp.(
                tuple_entries([
                  labeled("a", string("aval")),
                  labeled("b", string("bval")),
                ])
              ),
            );
          /* the remaining entries keep their labels */
          let actual =
            switch (actual) {
            | Matches((pivot, rest)) =>
              Matches((pivot, F.Exp.tuple_entries(rest)))
            | IndetMatch => IndetMatch
            | DoesNotMatch => DoesNotMatch
            };
          let expected = (
            "aval",
            F.Exp.(tuple_entries([labeled("b", string("bval"))])),
          );
          check(
            unboxed_testable(pair(Alcotest.string, exp)),
            "Pivot request",
            Matches(expected),
            actual,
          );
        },
      ),
      test_does_not_match(
        "Pivot request with no entry under the label",
        pair(Alcotest.string, list(Alcotest.pass)),
        TupleElementPivot("a"),
        F.Exp.(tuple_entries([labeled("b", string("bval"))])),
      ),
      test_indet_match(
        "Pivot request beside a label not known yet",
        pair(Alcotest.string, list(Alcotest.pass)),
        TupleElementPivot("a"),
        F.Exp.(
          tuple_entries([
            Labeled(
              IdTagged.IdTag.fresh(),
              Language.Label.temp(EmptyHole),
              string("aval"),
            ),
            labeled("b", string("bval")),
          ])
        ),
      ),
      test_case(
        "Dot projection of a labeled entry with a cast value",
        `Quick,
        () => {
          open F;
          let orig =
            Exp.(
              tuple_entries([
                labeled("j", asc(int(1), Typ.unknown(Internal))),
                Unlabeled(asc(int(3), Typ.unknown(Internal))),
              ])
            );
          let actual =
            switch (unbox(LabeledTupleProjection("j"), orig)) {
            | Matches(Entries(entries)) =>
              Matches(Exp.tuple_entries(entries))
            | Matches(Elements(elements, ty)) =>
              Matches(Exp.list_lit(~ty, elements))
            | IndetMatch => IndetMatch
            | DoesNotMatch => DoesNotMatch
            };
          check(
            unboxed_testable(exp),
            "Dot projection of a labeled entry with a cast value",
            Matches(orig),
            actual,
          );
        },
      ),
    ]
  );
let tests = ("Unboxing", arity_law @ examples);
