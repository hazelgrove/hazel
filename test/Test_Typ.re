open Alcotest;
open Language;

let typ = testable(Fmt.using(Ty.show, Fmt.string), Ty.fast_equal);

/* A type written with the grammar's builders, computed */
let computed = (ty: Typ.t): Ty.t => Typ.compute(Ctx.empty, ty);

let meet_tests = (
  "Ty.meet",
  IdTagged.FreshGrammar.Typ.[
    /* The empty label is a label like any other, not a wildcard */
    test_case(
      "An empty label meets only itself",
      `Quick,
      () => {
        let labeled_int = l =>
          computed(
            prod_entries([labeled(LabelName.of_literal(l), int())]),
          );
        check(
          Alcotest.bool,
          "`` and a",
          true,
          Option.is_none(
            Ty.meet(Ctx.empty, labeled_int(""), labeled_int("a")),
          ),
        );
        check(
          Alcotest.bool,
          "`` and ``",
          true,
          Option.is_some(
            Ty.meet(Ctx.empty, labeled_int(""), labeled_int("")),
          ),
        );
      },
    ),
    test_case(
      "Typ meet on polymorphic types",
      `Quick,
      () => {
        let t =
          Ty.meet(
            Builtins.ctx_init(Some(Int)),
            computed(
              Poly(
                Var(TypVar.of_literal("a")) |> TPat.temp,
                Var(TypVar.of_literal("a")) |> Typ.temp,
              )
              |> Typ.temp,
            ),
            computed(
              Poly(
                Var(TypVar.of_literal("b")) |> TPat.temp,
                Var(TypVar.of_literal("b")) |> Typ.temp,
              )
              |> Typ.temp,
            ),
          );
        check(
          option(testable(Fmt.using(Ty.show, Fmt.string), Ty.fast_equal)),
          "Type all alpha equivalent",
          Some(
            computed(
              Poly(
                Var(TypVar.of_literal("a")) |> TPat.temp,
                Var(TypVar.of_literal("a")) |> Typ.temp,
              )
              |> Typ.temp,
            ),
          ),
          t,
        );
      },
    ),
    test_case(
      "Typ meet on product projection with fully known types",
      `Quick,
      () => {
        let t =
          Ty.meet(
            Builtins.ctx_init(None),
            computed(int()),
            computed(
              prod_projection(
                prod_entries([
                  labeled(LabelName.of_literal("a"), int()),
                  labeled(LabelName.of_literal("b"), bool()),
                ]),
                IdTagged.FreshGrammar.Label.label(LabelName.of_literal("a")),
              ),
            ),
          );
        check(
          option(typ),
          "Meet product projections",
          Some(computed(int())),
          t,
        );
      },
    ),
    test_case(
      "Typ meet on product projection with unknown types",
      `Quick,
      () => {
        let t =
          Ty.meet(
            Builtins.ctx_init(None),
            computed(int()),
            computed(
              prod_projection(
                unknown(Internal),
                IdTagged.FreshGrammar.Label.label(LabelName.of_literal("a")),
              ),
            ),
          );
        check(
          option(typ),
          "Meet product projections with unknown",
          Some(computed(int())),
          t,
        );
      },
    ),
    test_case(
      "Typ meet on product projection with unknown label",
      `Quick,
      () => {
        let t =
          Ty.meet(
            Builtins.ctx_init(None),
            computed(int()),
            computed(
              prod_projection(
                prod_entries([
                  labeled(LabelName.of_literal("a"), int()),
                  labeled(LabelName.of_literal("b"), bool()),
                ]),
                IdTagged.FreshGrammar.Label.empty_hole(),
              ),
            ),
          );
        check(
          option(typ),
          "Meet product projections with unknown label",
          Some(computed(int())),
          t,
        );
      },
    ),
    test_case(
      "Typ meet on product extension with fully known extension types",
      `Quick,
      () => {
        let t =
          Ty.meet(
            Builtins.ctx_init(None),
            computed(
              prod_extension(
                prod_entries([
                  labeled(LabelName.of_literal("a"), int()),
                  Unlabeled(bool()),
                  labeled(LabelName.of_literal("b"), float()),
                ]),
                prod_entries([
                  labeled(LabelName.of_literal("c"), string()),
                  labeled(LabelName.of_literal("b"), bool()),
                  Unlabeled(nat()),
                ]),
              ),
            ),
            computed(
              prod_entries([
                labeled'(IdTagged.FreshGrammar.Label.empty_hole(), int()),
                Unlabeled(unknown(Internal)),
                labeled(LabelName.of_literal("b"), unknown(Internal)),
                Unlabeled(unknown(Internal)),
                Unlabeled(nat()),
              ]),
            ),
          );
        check(
          option(typ),
          "Meet product extensions",
          Some(
            computed(
              prod_entries([
                labeled(LabelName.of_literal("a"), int()),
                Unlabeled(bool()),
                labeled(LabelName.of_literal("b"), bool()),
                labeled(LabelName.of_literal("c"), string()),
                Unlabeled(nat()),
              ]),
            ),
          ),
          t,
        );
      },
    ),
    test_case(
      "Typ meet on two product extensions with known extension types",
      `Quick,
      () => {
        let t =
          Ty.meet(
            Builtins.ctx_init(None),
            computed(
              prod_extension(
                prod_entries([
                  labeled(LabelName.of_literal("a"), int()),
                  labeled(LabelName.of_literal("b"), bool()),
                ]),
                prod_entries([
                  Unlabeled(string()),
                  labeled(LabelName.of_literal("b"), float()),
                ]),
              ),
            ),
            computed(
              prod_extension(
                prod_entries([labeled(LabelName.of_literal("a"), int())]),
                prod_entries([
                  labeled(LabelName.of_literal("b"), float()),
                  Unlabeled(string()),
                ]),
              ),
            ),
          );
        check(
          option(typ),
          "Meet product extensions",
          Some(
            computed(
              prod_entries([
                labeled(LabelName.of_literal("a"), int()),
                labeled(LabelName.of_literal("b"), float()),
                Unlabeled(string()),
              ]),
            ),
          ),
          t,
        );
      },
    ),
  ],
);

let fast_equal_tests = (
  "Ty.fast_equal",
  [
    test_case(
      "Equality alpha equivalent",
      `Quick,
      () => {
        check(
          bool,
          "Poly alpha equivalent",
          true,
          Ty.fast_equal(
            computed(
              Poly(
                Var(TypVar.of_literal("a")) |> TPat.temp,
                Var(TypVar.of_literal("a")) |> Typ.temp,
              )
              |> Typ.temp,
            ),
            computed(
              Poly(
                Var(TypVar.of_literal("b")) |> TPat.temp,
                Var(TypVar.of_literal("b")) |> Typ.temp,
              )
              |> Typ.temp,
            ),
          ),
        );
        check(
          bool,
          "Poly non alpha equivalent",
          false,
          Equality.syntactic.typ(
            Poly(
              Var(TypVar.of_literal("a")) |> TPat.temp,
              Var(TypVar.of_literal("a")) |> Typ.temp,
            )
            |> Typ.temp,
            Poly(
              Var(TypVar.of_literal("b")) |> TPat.temp,
              Var(TypVar.of_literal("b")) |> Typ.temp,
            )
            |> Typ.temp,
          ),
        );
      },
    ),
  ],
);
let testable_id = testable(Fmt.using(Id.show, Fmt.string), Id.equal);
let diff_tests = (
  "Typ.diff",
  [
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name="diff identity",
        ~count=1000,
        QCheck_Util.arb_elab_typ(~minimal_idents=true, 7),
        typ =>
        List.is_empty(Typ.diff(typ, typ))
      ),
    ),
    test_case(
      "diff root different atom types",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let float_typ = Typ.fresh(Atom(Atom.Float));
        let expected = [Typ.rep_id(float_typ)];
        check(
          list(testable_id),
          "diff on different atom types",
          expected,
          Typ.diff(int_typ, float_typ),
        );
      },
    ),
    test_case(
      "diff Unknown on the dynamic side",
      `Quick,
      () => {
        /* Runtime can know less than statics -- a closure's domain reads as
           `?` -- and what it did not supply is not marked. */
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let unknown = Typ.fresh(Unknown(Internal));
        check(
          list(testable_id),
          "`?` against a concrete type marks nothing",
          [],
          Typ.diff(int_typ, unknown),
        );
        check(
          list(testable_id),
          "and nothing inside an arrow either",
          [],
          Typ.diff(
            Typ.fresh(Arrow(int_typ, int_typ)),
            Typ.fresh(Arrow(unknown, int_typ)),
          ),
        );
      },
    ),
    test_case(
      "diff arrow different codomain",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let float_typ = Typ.fresh(Atom(Atom.Float));
        let arrow1 = Typ.fresh(Arrow(int_typ, int_typ));
        let arrow2 = Typ.fresh(Arrow(int_typ, float_typ));
        let expected = [Typ.rep_id(float_typ)];
        check(
          list(testable_id),
          "diff on arrows with different codomains",
          expected,
          Typ.diff(arrow1, arrow2),
        );
      },
    ),
    test_case(
      "diff list different element",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let float_typ = Typ.fresh(Atom(Atom.Float));
        let list1 = Typ.fresh(List(int_typ));
        let list2 = Typ.fresh(List(float_typ));
        let expected = [Typ.rep_id(float_typ)];
        check(
          list(testable_id),
          "diff on lists with different elements",
          expected,
          Typ.diff(list1, list2),
        );
      },
    ),
    test_case(
      "diff arrow different domain",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let float_typ = Typ.fresh(Atom(Atom.Float));
        let string_typ = Typ.fresh(Atom(Atom.String));
        let arrow1 = Typ.fresh(Arrow(int_typ, string_typ));
        let arrow2 = Typ.fresh(Arrow(float_typ, string_typ));
        let expected = [Typ.rep_id(float_typ)];
        check(
          list(testable_id),
          "diff on arrows with different domains",
          expected,
          Typ.diff(arrow1, arrow2),
        );
      },
    ),
    test_case(
      "(Int, a) ~ (Int, String)",
      `Quick,
      () => {
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let string_typ = Typ.fresh(Atom(Atom.String));
        let var_a = Typ.fresh(Var(TypVar.of_literal("a")));
        let expected = [Typ.rep_id(string_typ)];
        check(
          list(testable_id),
          "diff on (Int, a) ~ (Int, String)",
          expected,
          Typ.diff(
            Typ.fresh(Prod([Unlabeled(int_typ), Unlabeled(var_a)])),
            Typ.fresh(Prod([Unlabeled(int_typ), Unlabeled(string_typ)])),
          ),
        );
      },
    ),
    test_case(
      "diff var different names",
      `Quick,
      () => {
        let var1 = Typ.fresh(Var(TypVar.of_literal("x")));
        let var2 = Typ.fresh(Var(TypVar.of_literal("y")));
        let expected = [Typ.rep_id(var2)];
        check(
          list(testable_id),
          "diff on vars with different names",
          expected,
          Typ.diff(var1, var2),
        );
      },
    ),
    test_case(
      "Recursive types with same tpat and type",
      `Quick,
      () => {
        let tpat_x = TPat.fresh(Var(TypVar.of_literal("x")));
        let var_x = Typ.fresh(Var(TypVar.of_literal("x")));
        let rec1 = Typ.fresh(Rec(tpat_x, var_x));
        let rec2 = Typ.fresh(Rec(tpat_x, var_x));
        let expected = [];
        check(
          list(testable_id),
          "diff on recursive types with same tpats",
          expected,
          Typ.diff(rec1, rec2),
        );
      },
    ),
    test_case(
      "Recursive types with different tpats",
      `Quick,
      () => {
        let rec1 =
          Typ.fresh(
            Rec(
              TPat.fresh(Var(TypVar.of_literal("x"))),
              Typ.fresh(Var(TypVar.of_literal("x"))),
            ),
          );
        let tpat_y = TPat.fresh(Var(TypVar.of_literal("y")));
        let var_y = Typ.fresh(Var(TypVar.of_literal("y")));
        let rec2 = Typ.fresh(Rec(tpat_y, var_y));

        let expected = [
          TPat.rep_id(tpat_y),
          Typ.rep_id(var_y),
          Typ.rep_id(rec2),
        ];
        check(
          list(testable_id),
          "diff on recursive types with different tpats",
          expected,
          Typ.diff(rec1, rec2),
        );
      },
    ),
    test_case(
      "diff Var alias expanded on right side",
      `Quick,
      () => {
        let ctx =
          Ctx.extend_tvar(
            Ctx.empty,
            {
              name: TypVar.of_literal("MyList"),
              id: Id.mk(),
              kind:
                Singleton(
                  computed(Typ.fresh(List(Typ.fresh(Atom(Atom.Int))))),
                ),
            },
          );
        let static_typ = Typ.fresh(List(Typ.fresh(Atom(Atom.Int))));
        let dynamic_typ = Typ.fresh(Var(TypVar.of_literal("MyList")));
        check(
          list(testable_id),
          "alias on right expands to same type",
          [],
          Typ.diff(~ctx, static_typ, dynamic_typ),
        );
      },
    ),
    test_case(
      "diff Var alias on right with partial diff",
      `Quick,
      () => {
        let ctx =
          Ctx.extend_tvar(
            Ctx.empty,
            {
              name: TypVar.of_literal("Pair"),
              id: Id.mk(),
              kind:
                Singleton(
                  computed(
                    Typ.fresh(
                      Prod([
                        Unlabeled(Typ.fresh(Atom(Atom.Int))),
                        Unlabeled(Typ.fresh(Atom(Atom.Bool))),
                      ]),
                    ),
                  ),
                ),
            },
          );
        let string_typ = Typ.fresh(Atom(Atom.String));
        let static_typ =
          Typ.fresh(
            Prod([
              Unlabeled(Typ.fresh(Atom(Atom.Int))),
              Unlabeled(string_typ),
            ]),
          );
        let dynamic_typ = Typ.fresh(Var(TypVar.of_literal("Pair")));
        /* The Bool in Pair's expansion differs from String, so the alias
           differs -- but it prints as the single token `Pair`, so the ids
           are that node's, not the expansion's, which appear nowhere. */
        check(
          list(testable_id),
          "a differing alias marks its own token",
          [Typ.rep_id(dynamic_typ)],
          Typ.diff(~ctx, static_typ, dynamic_typ),
        );
      },
    ),
    test_case(
      "diff both sides parenthesized",
      `Quick,
      () => {
        /* Preparing for printing parenthesizes both sides. The wrapped node is
           wholly replaced, so the parens go with it. */
        let int_typ = Typ.fresh(Atom(Atom.Int));
        let dynamic_typ = Typ.fresh(Parens(int_typ));
        check(
          list(testable_id),
          "parens around a replaced node are marked with it",
          [Typ.rep_id(dynamic_typ), Typ.rep_id(int_typ)],
          Typ.diff(
            Typ.fresh(Parens(Typ.fresh(Var(TypVar.of_literal("a"))))),
            dynamic_typ,
          ),
        );
      },
    ),
    test_case(
      "diff terminates on a cyclic alias chain",
      `Quick,
      () => {
        /* `type A = B in type B = A` -- neither side is self-referential, so
           TyAlias wraps neither in a Rec, and nothing but expanded_aliases
           stops diff following the chain forever. */
        let a_body = Typ.fresh(Var(TypVar.of_literal("B")));
        let b_body = Typ.fresh(Var(TypVar.of_literal("A")));
        let extend = (ctx, name, kind) =>
          Ctx.extend_tvar(
            ctx,
            {
              name,
              id: Id.mk(),
              kind,
            },
          );
        let ctx =
          Ctx.empty
          |> extend(
               _,
               TypVar.of_literal("A"),
               Singleton(computed(a_body)),
             )
          |> extend(_, TypVar.of_literal("B"), Singleton(computed(b_body)));
        let int_typ = Typ.fresh(Atom(Atom.Int));
        check(
          list(testable_id),
          "an unexpandable alias on the left marks the whole right side",
          [Typ.rep_id(int_typ)],
          Typ.diff(~ctx, Typ.fresh(Var(TypVar.of_literal("A"))), int_typ),
        );
        let var_a = Typ.fresh(Var(TypVar.of_literal("A")));
        check(
          list(testable_id),
          "on the right, the alias token's own id",
          [Typ.rep_id(var_a)],
          Typ.diff(~ctx, Typ.fresh(List(int_typ)), var_a),
        );
      },
    ),
    test_case(
      "diff terminates on a cyclic alias chain through parens",
      `Quick,
      () => {
        /* `type A = (B) in type B = (A)` -- the same cycle with a node that
           carries no meaning of its own in the way. */
        let extend = (ctx, name, kind) =>
          Ctx.extend_tvar(
            ctx,
            {
              name,
              id: Id.mk(),
              kind,
            },
          );
        let ctx =
          Ctx.empty
          |> extend(
               _,
               TypVar.of_literal("A"),
               Singleton(
                 computed(
                   Typ.fresh(
                     Parens(Typ.fresh(Var(TypVar.of_literal("B")))),
                   ),
                 ),
               ),
             )
          |> extend(
               _,
               TypVar.of_literal("B"),
               Singleton(
                 computed(
                   Typ.fresh(
                     Parens(Typ.fresh(Var(TypVar.of_literal("A")))),
                   ),
                 ),
               ),
             );
        let int_typ = Typ.fresh(Atom(Atom.Int));
        check(
          list(testable_id),
          "an unexpandable alias on the left marks the whole right side",
          [Typ.rep_id(int_typ)],
          Typ.diff(~ctx, Typ.fresh(Var(TypVar.of_literal("A"))), int_typ),
        );
      },
    ),
    test_case(
      "diff Sum missing constructor in dynamic",
      `Quick,
      () => {
        let ann = ConstructorMap.empty_variant_ann;
        let static_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant(
                Constructor.of_literal("None"),
                ann,
                None,
              ),
              ConstructorMap.Variant(
                Constructor.of_literal("Some"),
                ann,
                Some(Typ.fresh(Atom(Atom.Int))),
              ),
            ]),
          );
        let some_int = Typ.fresh(Atom(Atom.Int));
        let dynamic_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant(
                Constructor.of_literal("Some"),
                ann,
                Some(some_int),
              ),
            ]),
          );
        let result = Typ.diff(static_typ, dynamic_typ);
        /* A constructor missing on the right makes the whole Sum different. */
        check(
          bool,
          "missing constructor marks all dynamic IDs",
          true,
          List.length(result) > 0,
        );
      },
    ),
    test_case(
      "diff Sum extra constructor in dynamic",
      `Quick,
      () => {
        let ann = ConstructorMap.empty_variant_ann;
        let ann_with_id = ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ());
        let static_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant(Constructor.of_literal("A"), ann, None),
            ]),
          );
        let dynamic_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant(Constructor.of_literal("A"), ann, None),
              ConstructorMap.Variant(
                Constructor.of_literal("B"),
                ann_with_id,
                None,
              ),
            ]),
          );
        let result = Typ.diff(static_typ, dynamic_typ);
        /* B is extra on the right, so its variant_ann id is in the diff. */
        check(
          bool,
          "extra constructor produces diff",
          true,
          List.length(result) > 0,
        );
      },
    ),
    test_case(
      "diff Sum same constructors no diff",
      `Quick,
      () => {
        let ann = ConstructorMap.empty_variant_ann;
        let static_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant(Constructor.of_literal("A"), ann, None),
              ConstructorMap.Variant(Constructor.of_literal("B"), ann, None),
            ]),
          );
        let dynamic_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant(Constructor.of_literal("A"), ann, None),
              ConstructorMap.Variant(Constructor.of_literal("B"), ann, None),
            ]),
          );
        check(
          list(testable_id),
          "same constructors produce no diff",
          [],
          Typ.diff(static_typ, dynamic_typ),
        );
      },
    ),
  ],
);

let meet_rec_binder_tests = {
  module F = IdTagged.FreshGrammar;
  let ctx = Builtins.ctx_init(None);
  let rec_ = (x, body) => F.Typ.rec_(F.TPat.var(x), body(F.Typ.var(x)));
  let poly = (x, body) => F.Typ.poly(F.TPat.var(x), body(F.Typ.var(x)));
  let case = (name, ty1, ty2, expected) =>
    test_case(name, `Quick, () =>
      check(option(typ), name, expected, Ty.meet(ctx, ty1, ty2))
    );
  /* With `x` and `b` aliases of Int, a free `x` or `b` is Int, and must not
     become the other type's bound variable. Each pair is met both ways. */
  let binder_capture_cases = {
    let ctx =
      List.fold_left(["x", "b"], ~init=ctx, ~f=(ctx, name) =>
        Ctx.extend_alias(
          ctx,
          TypVar.of_literal(name),
          Id.invalid,
          computed(F.Typ.int()),
        )
      );
    let consistent = (name, ty1, ty2, expected) =>
      test_case(name, `Quick, () =>
        List.iter([(ty1, ty2), (ty2, ty1)], ~f=((ty1, ty2)) =>
          check(
            bool,
            name,
            expected,
            Option.is_some(Ty.meet(ctx, ty1, ty2)),
          )
        )
      );
    let hole_rec = body => F.Typ.rec_(F.TPat.empty_hole(), body);
    [
      consistent(
        "a name free beside a hole binder is not the other's bound variable",
        computed(
          rec_(TypVar.of_literal("x"), x => F.Typ.prod([x, F.Typ.int()])),
        ),
        computed(
          hole_rec(
            F.Typ.prod([F.Typ.var(TypVar.of_literal("x")), F.Typ.int()]),
          ),
        ),
        false,
      ),
      consistent(
        "renaming to the other binder captures no free name",
        computed(rec_(TypVar.of_literal("b"), b => F.Typ.prod([b, b]))),
        computed(
          rec_(TypVar.of_literal("a"), a =>
            F.Typ.prod([a, F.Typ.var(TypVar.of_literal("b"))])
          ),
        ),
        false,
      ),
      consistent(
        "a free name meets what it stands for",
        computed(
          rec_(TypVar.of_literal("b"), b => F.Typ.prod([b, F.Typ.int()])),
        ),
        computed(
          rec_(TypVar.of_literal("a"), a =>
            F.Typ.prod([a, F.Typ.var(TypVar.of_literal("b"))])
          ),
        ),
        true,
      ),
      consistent(
        "a polymorphic identity is not a function returning a free name",
        computed(poly(TypVar.of_literal("b"), b => F.Typ.arrow(b, b))),
        computed(
          poly(TypVar.of_literal("a"), a =>
            F.Typ.arrow(a, F.Typ.var(TypVar.of_literal("b")))
          ),
        ),
        false,
      ),
      consistent(
        "a name free beside a hole type binder is not the other's bound variable",
        computed(
          poly(TypVar.of_literal("x"), x => F.Typ.prod([x, F.Typ.int()])),
        ),
        computed(
          F.Typ.poly(
            F.TPat.empty_hole(),
            F.Typ.prod([F.Typ.var(TypVar.of_literal("x")), F.Typ.int()]),
          ),
        ),
        false,
      ),
      consistent(
        "a polymorphic type meets a hole type binder over an unknown body",
        computed(poly(TypVar.of_literal("a"), a => F.Typ.arrow(a, a))),
        computed(F.Typ.poly(F.TPat.empty_hole(), F.Typ.unknown(Internal))),
        true,
      ),
    ];
  };
  (
    "Ty.meet on recursive and polymorphic types",
    [
      case(
        "differently named binders are the same variable",
        computed(
          rec_(TypVar.of_literal("a"), a => F.Typ.prod([a, F.Typ.int()])),
        ),
        computed(
          rec_(TypVar.of_literal("b"), b => F.Typ.prod([b, F.Typ.int()])),
        ),
        Some(
          computed(
            rec_(TypVar.of_literal("a"), a => F.Typ.prod([a, F.Typ.int()])),
          ),
        ),
      ),
      case(
        "a recursive occurrence is not a hole",
        computed(
          rec_(TypVar.of_literal("a"), a => F.Typ.prod([a, F.Typ.int()])),
        ),
        computed(
          rec_(TypVar.of_literal("b"), _ =>
            F.Typ.prod([F.Typ.bool(), F.Typ.int()])
          ),
        ),
        None,
      ),
    ]
    @ binder_capture_cases,
  );
};

let alias_def =
  testable(
    Fmt.using(Ty.show_alias_def, Fmt.string),
    (a: Ty.alias_def, b: Ty.alias_def) =>
    switch (a, b) {
    | (Plain, Plain) => true
    | (Recursive(a), Recursive(b)) => Ty.fast_equal(a, b)
    | (Plain | Recursive(_), _) => false
    }
  );

let recursive_def_tests = {
  module F = IdTagged.FreshGrammar;
  let int_and = ty => F.Typ.prod([F.Typ.int(), ty]);
  let case = (name, alias, def, expected) =>
    test_case(name, `Quick, () =>
      check(
        alias_def,
        name,
        expected,
        Typ.recursive_def(Ctx.empty, alias, def),
      )
    );
  (
    "Typ.recursive_def",
    [
      case(
        "a definition not mentioning the alias is plain",
        TypVar.of_literal("T"),
        int_and(F.Typ.int()),
        Ty.Plain,
      ),
      case(
        "a definition mentioning the alias is recursive, as written",
        TypVar.of_literal("T"),
        int_and(F.Typ.var(TypVar.of_literal("T"))),
        Ty.Recursive(
          computed(
            F.Typ.rec_(
              F.TPat.var(TypVar.of_literal("T")),
              int_and(F.Typ.var(TypVar.of_literal("T"))),
            ),
          ),
        ),
      ),
      case(
        "a definition mentioning the alias only through a projection is recursive, as written",
        TypVar.of_literal("M"),
        F.Typ.prod_entries([
          F.Typ.labeled(
            LabelName.of_literal("T"),
            F.Typ.prod_projection(
              F.Typ.var(TypVar.of_literal("M")),
              F.Label.label(LabelName.of_literal("T")),
            ),
          ),
        ]),
        Ty.Recursive(
          computed(
            F.Typ.rec_(
              F.TPat.var(TypVar.of_literal("M")),
              F.Typ.prod_entries([
                F.Typ.labeled(
                  LabelName.of_literal("T"),
                  F.Typ.prod_projection(
                    F.Typ.var(TypVar.of_literal("M")),
                    F.Label.label(LabelName.of_literal("T")),
                  ),
                ),
              ]),
            ),
          ),
        ),
      ),
      case(
        "the alias alone is the non-contractive recursive type",
        TypVar.of_literal("T"),
        F.Typ.var(TypVar.of_literal("T")),
        Ty.Recursive(
          computed(
            F.Typ.rec_(
              F.TPat.var(TypVar.of_literal("T")),
              F.Typ.var(TypVar.of_literal("T")),
            ),
          ),
        ),
      ),
      case(
        "the alias in parentheses is the non-contractive recursive type",
        TypVar.of_literal("T"),
        F.Typ.parens(F.Typ.var(TypVar.of_literal("T"))),
        Ty.Recursive(
          computed(
            F.Typ.rec_(
              F.TPat.var(TypVar.of_literal("T")),
              F.Typ.var(TypVar.of_literal("T")),
            ),
          ),
        ),
      ),
    ],
  );
};

let unroll_tests = {
  module F = IdTagged.FreshGrammar;
  let x = F.TPat.var(TypVar.of_literal("x"));
  let y = F.TPat.var(TypVar.of_literal("y"));
  let int_list =
    F.Typ.rec_(
      x,
      F.Typ.prod([F.Typ.int(), F.Typ.var(TypVar.of_literal("x"))]),
    );
  let case = (name, expected, ty) =>
    test_case(name, `Quick, () =>
      check(option(typ), name, expected, Ty.unroll(ty))
    );
  (
    "Ty.unroll",
    [
      case(
        "a productive type unrolls one level",
        Some(computed(F.Typ.prod([F.Typ.int(), int_list]))),
        computed(int_list),
      ),
      case(
        "a self-loop has no unrolling",
        None,
        computed(F.Typ.rec_(x, F.Typ.var(TypVar.of_literal("x")))),
      ),
      case(
        "binders around a self-loop have no unrolling",
        None,
        computed(
          F.Typ.rec_(x, F.Typ.rec_(y, F.Typ.var(TypVar.of_literal("x")))),
        ),
      ),
      case(
        "a self-loop in parentheses has no unrolling",
        None,
        computed(
          F.Typ.rec_(x, F.Typ.parens(F.Typ.var(TypVar.of_literal("x")))),
        ),
      ),
      case(
        "a self-loop under a binder with a hole has no unrolling",
        None,
        computed(
          F.Typ.rec_(
            x,
            F.Typ.rec_(
              F.TPat.empty_hole(),
              F.Typ.var(TypVar.of_literal("x")),
            ),
          ),
        ),
      ),
      case(
        "a self-loop under a projector has no unrolling",
        None,
        computed(
          F.Typ.rec_(
            x,
            F.Typ.projector(
              {
                kind: Fold,
                model: "",
              },
              F.Typ.var(TypVar.of_literal("x")),
            ),
          ),
        ),
      ),
      {
        let inner =
          F.Typ.rec_(
            y,
            F.Typ.prod([
              F.Typ.var(TypVar.of_literal("x")),
              F.Typ.var(TypVar.of_literal("y")),
            ]),
          );
        let outer =
          F.Typ.rec_(
            x,
            F.Typ.prod([F.Typ.var(TypVar.of_literal("x")), inner]),
          );
        case(
          "nested binders unroll to the first non-Rec head",
          Some(
            computed(
              F.Typ.prod([
                outer,
                F.Typ.rec_(
                  y,
                  F.Typ.prod([outer, F.Typ.var(TypVar.of_literal("y"))]),
                ),
              ]),
            ),
          ),
          computed(F.Typ.rec_(x, inner)),
        );
      },
      case(
        "a binder with a hole unrolls to its body",
        Some(computed(F.Typ.prod([F.Typ.int(), int_list]))),
        computed(
          F.Typ.rec_(
            x,
            F.Typ.rec_(
              F.TPat.empty_hole(),
              F.Typ.prod([F.Typ.int(), F.Typ.var(TypVar.of_literal("x"))]),
            ),
          ),
        ),
      ),
      case(
        "a non-recursive type is unchanged",
        Some(computed(F.Typ.int())),
        computed(F.Typ.int()),
      ),
    ],
  );
};

let meet_rec_tests = {
  module F = IdTagged.FreshGrammar;
  let ctx = Builtins.ctx_init(None);
  let t = F.TPat.var(TypVar.of_literal("T"));
  let unknown = () => F.Typ.unknown(Internal);
  let rec_prod =
    F.Typ.rec_(
      t,
      F.Typ.prod([F.Typ.var(TypVar.of_literal("T")), F.Typ.int()]),
    );
  let rec_prod_with_unknown =
    F.Typ.rec_(
      t,
      F.Typ.prod([unknown(), F.Typ.var(TypVar.of_literal("T"))]),
    );
  let case = (name, ctx, ty1, ty2, expected) =>
    test_case(name, `Quick, () =>
      check(option(typ), name, expected, Ty.meet(ctx, ty1, ty2))
    );
  (
    "Ty.meet through recursive types",
    [
      case(
        "a recursive type meets the shape of its unrolling as itself",
        ctx,
        computed(rec_prod),
        computed(F.Typ.prod([unknown(), F.Typ.int()])),
        Some(computed(rec_prod)),
      ),
      case(
        "on either side",
        ctx,
        computed(F.Typ.prod([unknown(), F.Typ.int()])),
        computed(rec_prod),
        Some(computed(rec_prod)),
      ),
      case(
        "a more precise other side gives the meet of the unrolling",
        ctx,
        computed(rec_prod_with_unknown),
        computed(F.Typ.prod([F.Typ.int(), unknown()])),
        Some(computed(F.Typ.prod([F.Typ.int(), rec_prod_with_unknown]))),
      ),
      case(
        "a shape the unrolling does not have meets nothing",
        ctx,
        computed(rec_prod),
        computed(F.Typ.bool()),
        None,
      ),
      case(
        "a self-loop meets nothing",
        ctx,
        computed(
          F.Typ.rec_(
            F.TPat.var(TypVar.of_literal("x")),
            F.Typ.var(TypVar.of_literal("x")),
          ),
        ),
        computed(F.Typ.int()),
        None,
      ),
      case(
        "through the alias name",
        Ctx.extend_alias(
          ctx,
          TypVar.of_literal("T"),
          Id.invalid,
          computed(rec_prod),
        ),
        computed(F.Typ.var(TypVar.of_literal("T"))),
        computed(F.Typ.prod([unknown(), F.Typ.int()])),
        Some(computed(F.Typ.var(TypVar.of_literal("T")))),
      ),
    ],
  );
};

/* Pairs that regenerate themselves when unrolled: the comparison must come
   back to a pair it has seen and stop there. */
let meet_out_of_phase_tests = {
  module F = IdTagged.FreshGrammar;
  let ctx = Builtins.ctx_init(None);
  let b = F.TPat.var(TypVar.of_literal("b"));
  /* rec b -> Int -> Int -> b */
  let two_step =
    F.Typ.rec_(
      b,
      F.Typ.arrow(
        F.Typ.int(),
        F.Typ.arrow(F.Typ.int(), F.Typ.var(TypVar.of_literal("b"))),
      ),
    );
  let consistent = (name, ty1, ty2, expected) =>
    test_case(name, `Quick, () =>
      check(bool, name, expected, Option.is_some(Ty.meet(ctx, ty1, ty2)))
    );
  (
    "Ty.meet on out-of-phase recursive types",
    [
      consistent(
        "a recursive type against its other phase is consistent",
        computed(two_step),
        computed(F.Typ.arrow(F.Typ.int(), two_step)),
        true,
      ),
      consistent(
        "on either side",
        computed(F.Typ.arrow(F.Typ.int(), two_step)),
        computed(two_step),
        true,
      ),
      consistent(
        "a mismatch in the other phase is found",
        computed(two_step),
        computed(F.Typ.arrow(F.Typ.bool(), two_step)),
        false,
      ),
    ],
  );
};

/* Equality of computed types, ids included */
let ty_with_ids =
  testable(
    Fmt.using(Ty.show, Fmt.string),
    TyBase.equal(
      IdTag.equal_internal,
      Grammar.equal_exp_t(IdTag.equal_internal),
    ),
  );

let compute_tests = {
  module F = IdTagged.FreshGrammar;
  let computed_at = (ty: Typ.t, term: Ty.term): Ty.t => {
    term,
    annotation: ty.annotation,
  };
  (
    "Typ.compute",
    [
      test_case(
        "drops parentheses",
        `Quick,
        () => {
          let int = F.Typ.int();
          check(
            ty_with_ids,
            "the inner type",
            computed(int),
            computed(F.Typ.parens(int)),
          );
        },
      ),
      test_case(
        "a signature is the product of its lets",
        `Quick,
        () => {
          let sig_ = F.Typ.sig_([]);
          check(
            ty_with_ids,
            "the empty product",
            computed_at(sig_, Prod([])),
            computed(sig_),
          );
        },
      ),
      test_case(
        "a multi-hole keeps only its kind",
        `Quick,
        () => {
          let hole = F.Typ.unknown(Hole(MultiHole([Typ(F.Typ.int())])));
          check(
            ty_with_ids,
            "a multi-hole",
            computed_at(hole, Unknown(Hole(MultiHole))),
            computed(hole),
          );
        },
      ),
      test_case(
        "an explicitly unlabeled entry is unlabeled",
        `Quick,
        () => {
          let int = F.Typ.int();
          let prod =
            F.Typ.prod_entries([
              Labeled(
                IdTag.Internal.fresh(),
                F.Label.explicit_nonlabel(),
                int,
              ),
            ]);
          check(
            ty_with_ids,
            "unlabeled",
            computed_at(prod, Prod([Unlabeled(computed(int))])),
            computed(prod),
          );
        },
      ),
      test_case(
        "a hole label has no name",
        `Quick,
        () => {
          let (eq, label, int) = (
            IdTagged.IdTag.fresh(),
            F.Label.empty_hole(),
            F.Typ.int(),
          );
          let prod =
            F.Typ.prod_entries([
              Labeled(IdTag.Internal.of_tag(eq), label, int),
            ]);
          check(
            ty_with_ids,
            "no name",
            computed_at(
              prod,
              Prod([
                Labeled(
                  IdTag.Internal.of_tag(eq),
                  {
                    term: None,
                    annotation: label.annotation,
                  },
                  computed(int),
                ),
              ]),
            ),
            computed(prod),
          );
        },
      ),
      test_case(
        "of_ty writes a hole label as an empty one",
        `Quick,
        () => {
          let prod =
            F.Typ.prod_entries([
              Labeled(
                IdTag.Internal.fresh(),
                F.Label.invalid("1"),
                F.Typ.int(),
              ),
            ]);
          check(
            bool,
            "an empty label",
            true,
            switch (Typ.of_ty(computed(prod)).term) {
            | Prod([Labeled(_, {term: EmptyHole, _}, _)]) => true
            | _ => false
            },
          );
        },
      ),
      QCheck_alcotest.to_alcotest(
        ~speed_level=`Quick,
        QCheck.Test.make(
          ~name="compute reads back what of_ty writes",
          ~count=500,
          QCheck.make(QCheck_Grammar.syntax_typ(~fuel=8)),
          s => {
            let ctx = Builtins.ctx_init(None);
            let c = Typ.compute(ctx, Statics.elaborate_typ(ctx, s));
            TyBase.equal(
              IdTag.equal_internal,
              Grammar.equal_exp_t(IdTag.equal_internal),
              Typ.compute(ctx, Typ.of_ty(c)),
              c,
            );
          },
        ),
      ),
    ],
  );
};

let tests = [
  compute_tests,
  meet_tests,
  meet_rec_binder_tests,
  meet_rec_tests,
  meet_out_of_phase_tests,
  fast_equal_tests,
  diff_tests,
  recursive_def_tests,
  unroll_tests,
];
