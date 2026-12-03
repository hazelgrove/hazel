open Alcotest;
open Language;

let typ = testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal);

let meet_tests = (
  "Typ.meet",
  IdTagged.FreshGrammar.Typ.[
    test_case(
      "Typ meet on polymorphic types",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(Some(Int)),
            Poly(Var("a") |> TPat.temp, Var("a") |> Typ.temp) |> Typ.temp,
            Poly(Var("b") |> TPat.temp, Var("b") |> Typ.temp) |> Typ.temp,
          );
        check(
          option(testable(Fmt.using(Typ.show, Fmt.string), Typ.fast_equal)),
          "Type all alpha equivalent",
          Some(
            Poly(Var("a") |> TPat.temp, Var("a") |> Typ.temp) |> Typ.temp,
          ),
          t,
        );
      },
    ),
    /* The empty label (written ``) is a label like any other, not a
       wildcard */
    test_case(
      "An empty label meets only itself",
      `Quick,
      () => {
        let labeled_int = l => prod([tup_label(label(l), int())]);
        check(
          option(typ),
          "`` and a",
          None,
          Typ.meet(
            Builtins.ctx_init(None),
            labeled_int(""),
            labeled_int("a"),
          ),
        );
        check(
          Alcotest.bool,
          "`` and ``",
          true,
          Option.is_some(
            Typ.meet(
              Builtins.ctx_init(None),
              labeled_int(""),
              labeled_int(""),
            ),
          ),
        );
      },
    ),
    test_case(
      "Typ meet on product projection with fully known types",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            int(),
            prod_projection(
              prod([
                tup_label(label("a"), int()),
                tup_label(label("b"), bool()),
              ]),
              label("a"),
            ),
          );
        check(option(typ), "Meet product projections", Some(int()), t);
      },
    ),
    test_case(
      "Typ meet on product projection with unknown types",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            int(),
            prod_projection(unknown(Internal), label("a")),
          );
        check(
          option(typ),
          "Meet product projections with unknown",
          Some(int()),
          t,
        );
      },
    ),
    test_case(
      "Typ meet on product projection with unknown label",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            int(),
            prod_projection(
              prod([
                tup_label(label("a"), int()),
                tup_label(label("b"), bool()),
              ]),
              unknown(Internal),
            ),
          );
        check(
          option(typ),
          "Meet product projections with unknown label",
          Some(int()),
          t,
        );
      },
    ),
    test_case(
      "Typ meet on product extension with fully known extension types",
      `Quick,
      () => {
        let t =
          Typ.meet(
            Builtins.ctx_init(None),
            prod_extension(
              prod([
                tup_label(label("a"), int()),
                bool(),
                tup_label(label("b"), float()),
              ]),
              prod([
                tup_label(label("c"), string()),
                tup_label(label("b"), bool()),
                nat(),
              ]),
            ),
            prod([
              tup_label(unknown(Internal), int()),
              unknown(Internal),
              tup_label(label("b"), unknown(Internal)),
              unknown(Internal),
              nat(),
            ]),
          );
        check(
          option(typ),
          "Meet product extensions",
          Some(
            prod([
              tup_label(label("a"), int()),
              bool(),
              tup_label(label("b"), bool()),
              tup_label(label("c"), string()),
              nat(),
            ]),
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
          Typ.meet(
            Builtins.ctx_init(None),
            prod_extension(
              prod([
                tup_label(label("a"), int()),
                tup_label(label("b"), bool()),
              ]),
              prod([string(), tup_label(label("b"), float())]),
            ),
            prod_extension(
              prod([tup_label(label("a"), int())]),
              prod([tup_label(label("b"), float()), string()]),
            ),
          );
        check(
          option(typ),
          "Meet product extensions",
          Some(
            prod([
              tup_label(label("a"), int()),
              tup_label(label("b"), float()),
              string(),
            ]),
          ),
          t,
        );
      },
    ),
  ],
);

let fast_equal_tests = (
  "Typ.fast_equal",
  [
    test_case(
      "Equality alpha equivalent",
      `Quick,
      () => {
        check(
          bool,
          "Poly alpha equivalent",
          true,
          Typ.fast_equal(
            Poly(Var("a") |> TPat.temp, Var("a") |> Typ.temp) |> Typ.temp,
            Poly(Var("b") |> TPat.temp, Var("b") |> Typ.temp) |> Typ.temp,
          ),
        );
        check(
          bool,
          "Poly non alpha equivalent",
          false,
          Equality.syntactic.typ(
            Poly(Var("a") |> TPat.temp, Var("a") |> Typ.temp) |> Typ.temp,
            Poly(Var("b") |> TPat.temp, Var("b") |> Typ.temp) |> Typ.temp,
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
        QCheck_Util.arb_typ(~minimal_idents=true, 7),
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
        let var_a = Typ.fresh(Var("a"));
        let expected = [Typ.rep_id(string_typ)];
        check(
          list(testable_id),
          "diff on (Int, a) ~ (Int, String)",
          expected,
          Typ.diff(
            Typ.fresh(Prod([int_typ, var_a])),
            Typ.fresh(Prod([int_typ, string_typ])),
          ),
        );
      },
    ),
    test_case(
      "diff var different names",
      `Quick,
      () => {
        let var1 = Typ.fresh(Var("x"));
        let var2 = Typ.fresh(Var("y"));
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
        let tpat_x = TPat.fresh(Var("x"));
        let var_x = Typ.fresh(Var("x"));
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
          Typ.fresh(Rec(TPat.fresh(Var("x")), Typ.fresh(Var("x"))));
        let tpat_y = TPat.fresh(Var("y"));
        let var_y = Typ.fresh(Var("y"));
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
              name: "MyList",
              id: Id.mk(),
              kind: Singleton(Typ.fresh(List(Typ.fresh(Atom(Atom.Int))))),
              typ_kind: TypKind.Type,
            },
          );
        let static_typ = Typ.fresh(List(Typ.fresh(Atom(Atom.Int))));
        let dynamic_typ = Typ.fresh(Var("MyList"));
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
              name: "Pair",
              id: Id.mk(),
              typ_kind: TypKind.Type,
              kind:
                Singleton(
                  Typ.fresh(
                    Prod([
                      Typ.fresh(Atom(Atom.Int)),
                      Typ.fresh(Atom(Atom.Bool)),
                    ]),
                  ),
                ),
            },
          );
        let string_typ = Typ.fresh(Atom(Atom.String));
        let static_typ =
          Typ.fresh(Prod([Typ.fresh(Atom(Atom.Int)), string_typ]));
        let dynamic_typ = Typ.fresh(Var("Pair"));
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
          Typ.diff(Typ.fresh(Parens(Typ.fresh(Var("a")))), dynamic_typ),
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
        let a_body = Typ.fresh(Var("B"));
        let b_body = Typ.fresh(Var("A"));
        let extend = (ctx, name, kind) =>
          Ctx.extend_tvar(
            ctx,
            {
              name,
              id: Id.mk(),
              typ_kind: TypKind.Type,
              kind,
            },
          );
        let ctx =
          Ctx.empty
          |> extend(_, "A", Singleton(a_body))
          |> extend(_, "B", Singleton(b_body));
        let int_typ = Typ.fresh(Atom(Atom.Int));
        check(
          list(testable_id),
          "an unexpandable alias on the left marks the whole right side",
          [Typ.rep_id(int_typ)],
          Typ.diff(~ctx, Typ.fresh(Var("A")), int_typ),
        );
        let var_a = Typ.fresh(Var("A"));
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
              typ_kind: TypKind.Type,
              kind,
            },
          );
        let ctx =
          Ctx.empty
          |> extend(
               _,
               "A",
               Singleton(Typ.fresh(Parens(Typ.fresh(Var("B"))))),
             )
          |> extend(
               _,
               "B",
               Singleton(Typ.fresh(Parens(Typ.fresh(Var("A"))))),
             );
        let int_typ = Typ.fresh(Atom(Atom.Int));
        check(
          list(testable_id),
          "an unexpandable alias on the left marks the whole right side",
          [Typ.rep_id(int_typ)],
          Typ.diff(~ctx, Typ.fresh(Var("A")), int_typ),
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
              ConstructorMap.Variant("None", ann, None),
              ConstructorMap.Variant(
                "Some",
                ann,
                Some(Typ.fresh(Atom(Atom.Int))),
              ),
            ]),
          );
        let some_int = Typ.fresh(Atom(Atom.Int));
        let dynamic_typ =
          Typ.fresh(
            Sum([ConstructorMap.Variant("Some", ann, Some(some_int))]),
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
          Typ.fresh(Sum([ConstructorMap.Variant("A", ann, None)]));
        let dynamic_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant("A", ann, None),
              ConstructorMap.Variant("B", ann_with_id, None),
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
              ConstructorMap.Variant("A", ann, None),
              ConstructorMap.Variant("B", ann, None),
            ]),
          );
        let dynamic_typ =
          Typ.fresh(
            Sum([
              ConstructorMap.Variant("A", ann, None),
              ConstructorMap.Variant("B", ann, None),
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
      check(option(typ), name, expected, Typ.meet(ctx, ty1, ty2))
    );
  /* With `x` and `b` aliases of Int, a free `x` or `b` is Int, and must not
     become the other type's bound variable. Each pair is met both ways. */
  let binder_capture_cases = {
    let ctx =
      List.fold_left(["x", "b"], ~init=ctx, ~f=(ctx, name) =>
        Ctx.extend_alias(ctx, name, Id.invalid, F.Typ.int())
      );
    let consistent = (name, ty1, ty2, expected) =>
      test_case(name, `Quick, () =>
        List.iter([(ty1, ty2), (ty2, ty1)], ~f=((ty1, ty2)) =>
          check(
            bool,
            name,
            expected,
            Option.is_some(Typ.meet(ctx, ty1, ty2)),
          )
        )
      );
    let hole_rec = body => F.Typ.rec_(F.TPat.empty_hole(), body);
    [
      consistent(
        "a name free beside a hole binder is not the other's bound variable",
        rec_("x", x => F.Typ.prod([x, F.Typ.int()])),
        hole_rec(F.Typ.prod([F.Typ.var("x"), F.Typ.int()])),
        false,
      ),
      consistent(
        "renaming to the other binder captures no free name",
        rec_("b", b => F.Typ.prod([b, b])),
        rec_("a", a => F.Typ.prod([a, F.Typ.var("b")])),
        false,
      ),
      consistent(
        "a free name meets what it stands for",
        rec_("b", b => F.Typ.prod([b, F.Typ.int()])),
        rec_("a", a => F.Typ.prod([a, F.Typ.var("b")])),
        true,
      ),
      consistent(
        "a polymorphic identity is not a function returning a free name",
        poly("b", b => F.Typ.arrow(b, b)),
        poly("a", a => F.Typ.arrow(a, F.Typ.var("b"))),
        false,
      ),
      consistent(
        "a name free beside a hole type binder is not the other's bound variable",
        poly("x", x => F.Typ.prod([x, F.Typ.int()])),
        F.Typ.poly(
          F.TPat.empty_hole(),
          F.Typ.prod([F.Typ.var("x"), F.Typ.int()]),
        ),
        false,
      ),
      consistent(
        "a polymorphic type meets a hole type binder over an unknown body",
        poly("a", a => F.Typ.arrow(a, a)),
        F.Typ.poly(F.TPat.empty_hole(), F.Typ.unknown(Internal)),
        true,
      ),
    ];
  };
  (
    "Typ.meet on recursive and polymorphic types",
    [
      case(
        "differently named binders are the same variable",
        rec_("a", a => F.Typ.prod([a, F.Typ.int()])),
        rec_("b", b => F.Typ.prod([b, F.Typ.int()])),
        Some(rec_("a", a => F.Typ.prod([a, F.Typ.int()]))),
      ),
      case(
        "a recursive occurrence is not a hole",
        rec_("a", a => F.Typ.prod([a, F.Typ.int()])),
        rec_("b", _ => F.Typ.prod([F.Typ.bool(), F.Typ.int()])),
        None,
      ),
    ]
    @ binder_capture_cases,
  );
};

let alias_def =
  testable(
    Fmt.using(Typ.show_alias_def, Fmt.string),
    (a: Typ.alias_def, b: Typ.alias_def) =>
    switch (a, b) {
    | (Plain, Plain) => true
    | (Recursive(a), Recursive(b)) => Typ.fast_equal(a, b)
    | (Plain | Recursive(_), _) => false
    }
  );

let recursive_def_tests = {
  module F = IdTagged.FreshGrammar;
  let int_and = ty => F.Typ.prod([F.Typ.int(), ty]);
  let case = (name, alias, def, expected) =>
    test_case(name, `Quick, () =>
      check(alias_def, name, expected, Typ.recursive_def(alias, def))
    );
  (
    "Typ.recursive_def",
    [
      case(
        "a definition not mentioning the alias is plain",
        "T",
        int_and(F.Typ.int()),
        Typ.Plain,
      ),
      case(
        "a definition mentioning the alias is recursive, as written",
        "T",
        int_and(F.Typ.var("T")),
        Typ.Recursive(
          F.Typ.rec_(F.TPat.var("T"), int_and(F.Typ.var("T"))),
        ),
      ),
      case(
        "a definition mentioning the alias only through a projection is recursive, as written",
        "M",
        F.Typ.prod([
          F.Typ.tup_label(
            F.Typ.label("T"),
            F.Typ.prod_projection(F.Typ.var("M"), F.Typ.label("T")),
          ),
        ]),
        Typ.Recursive(
          F.Typ.rec_(
            F.TPat.var("M"),
            F.Typ.prod([
              F.Typ.tup_label(
                F.Typ.label("T"),
                F.Typ.prod_projection(F.Typ.var("M"), F.Typ.label("T")),
              ),
            ]),
          ),
        ),
      ),
      case(
        "the alias alone is the non-contractive recursive type",
        "T",
        F.Typ.var("T"),
        Typ.Recursive(F.Typ.rec_(F.TPat.var("T"), F.Typ.var("T"))),
      ),
      case(
        "the alias in parentheses is the non-contractive recursive type",
        "T",
        F.Typ.parens(F.Typ.var("T")),
        Typ.Recursive(F.Typ.rec_(F.TPat.var("T"), F.Typ.var("T"))),
      ),
    ],
  );
};

let unroll_tests = {
  module F = IdTagged.FreshGrammar;
  let x = F.TPat.var("x");
  let y = F.TPat.var("y");
  let int_list = F.Typ.rec_(x, F.Typ.prod([F.Typ.int(), F.Typ.var("x")]));
  let case = (name, expected, ty) =>
    test_case(name, `Quick, () =>
      check(option(typ), name, expected, Typ.unroll(ty))
    );
  (
    "Typ.unroll",
    [
      case(
        "a productive type unrolls one level",
        Some(F.Typ.prod([F.Typ.int(), int_list])),
        int_list,
      ),
      case(
        "a self-loop has no unrolling",
        None,
        F.Typ.rec_(x, F.Typ.var("x")),
      ),
      case(
        "binders around a self-loop have no unrolling",
        None,
        F.Typ.rec_(x, F.Typ.rec_(y, F.Typ.var("x"))),
      ),
      case(
        "a self-loop in parentheses has no unrolling",
        None,
        F.Typ.rec_(x, F.Typ.parens(F.Typ.var("x"))),
      ),
      case(
        "a self-loop under a binder with a hole has no unrolling",
        None,
        F.Typ.rec_(x, F.Typ.rec_(F.TPat.empty_hole(), F.Typ.var("x"))),
      ),
      case(
        "a self-loop under a projector has no unrolling",
        None,
        F.Typ.rec_(
          x,
          F.Typ.projector(
            {
              kind: Fold,
              model: "",
            },
            F.Typ.var("x"),
          ),
        ),
      ),
      case(
        "a self-loop under a non-label has no unrolling",
        None,
        F.Typ.rec_(
          x,
          F.Typ.tup_label(F.Typ.explicit_non_label(), F.Typ.var("x")),
        ),
      ),
      {
        let inner =
          F.Typ.rec_(y, F.Typ.prod([F.Typ.var("x"), F.Typ.var("y")]));
        let outer = F.Typ.rec_(x, F.Typ.prod([F.Typ.var("x"), inner]));
        case(
          "nested binders unroll to the first non-Rec head",
          Some(
            F.Typ.prod([
              outer,
              F.Typ.rec_(y, F.Typ.prod([outer, F.Typ.var("y")])),
            ]),
          ),
          F.Typ.rec_(x, inner),
        );
      },
      case(
        "a binder with a hole unrolls to its body",
        Some(F.Typ.prod([F.Typ.int(), int_list])),
        F.Typ.rec_(
          x,
          F.Typ.rec_(
            F.TPat.empty_hole(),
            F.Typ.prod([F.Typ.int(), F.Typ.var("x")]),
          ),
        ),
      ),
      case(
        "a non-recursive type is unchanged",
        Some(F.Typ.int()),
        F.Typ.int(),
      ),
    ],
  );
};

let meet_rec_tests = {
  module F = IdTagged.FreshGrammar;
  let ctx = Builtins.ctx_init(None);
  let t = F.TPat.var("T");
  let unknown = () => F.Typ.unknown(Internal);
  let rec_prod = F.Typ.rec_(t, F.Typ.prod([F.Typ.var("T"), F.Typ.int()]));
  let rec_prod_with_unknown =
    F.Typ.rec_(t, F.Typ.prod([unknown(), F.Typ.var("T")]));
  let case = (name, ctx, ty1, ty2, expected) =>
    test_case(name, `Quick, () =>
      check(option(typ), name, expected, Typ.meet(ctx, ty1, ty2))
    );
  (
    "Typ.meet through recursive types",
    [
      case(
        "a recursive type meets the shape of its unrolling as itself",
        ctx,
        rec_prod,
        F.Typ.prod([unknown(), F.Typ.int()]),
        Some(rec_prod),
      ),
      case(
        "on either side",
        ctx,
        F.Typ.prod([unknown(), F.Typ.int()]),
        rec_prod,
        Some(rec_prod),
      ),
      case(
        "a more precise other side gives the meet of the unrolling",
        ctx,
        rec_prod_with_unknown,
        F.Typ.prod([F.Typ.int(), unknown()]),
        Some(F.Typ.prod([F.Typ.int(), rec_prod_with_unknown])),
      ),
      case(
        "a shape the unrolling does not have meets nothing",
        ctx,
        rec_prod,
        F.Typ.bool(),
        None,
      ),
      case(
        "a self-loop meets nothing",
        ctx,
        F.Typ.rec_(F.TPat.var("x"), F.Typ.var("x")),
        F.Typ.int(),
        None,
      ),
      case(
        "through the alias name",
        Ctx.extend_alias(ctx, "T", Id.invalid, rec_prod),
        F.Typ.var("T"),
        F.Typ.prod([unknown(), F.Typ.int()]),
        Some(F.Typ.var("T")),
      ),
    ],
  );
};

/* Pairs that regenerate themselves when unrolled: the comparison must come
   back to a pair it has seen and stop there. */
let meet_out_of_phase_tests = {
  module F = IdTagged.FreshGrammar;
  let ctx = Builtins.ctx_init(None);
  let b = F.TPat.var("b");
  /* rec b -> Int -> Int -> b */
  let two_step =
    F.Typ.rec_(
      b,
      F.Typ.arrow(F.Typ.int(), F.Typ.arrow(F.Typ.int(), F.Typ.var("b"))),
    );
  let consistent = (name, ty1, ty2, expected) =>
    test_case(name, `Quick, () =>
      check(bool, name, expected, Option.is_some(Typ.meet(ctx, ty1, ty2)))
    );
  (
    "Typ.meet on out-of-phase recursive types",
    [
      consistent(
        "a recursive type against its other phase is consistent",
        two_step,
        F.Typ.arrow(F.Typ.int(), two_step),
        true,
      ),
      consistent(
        "on either side",
        F.Typ.arrow(F.Typ.int(), two_step),
        two_step,
        true,
      ),
      consistent(
        "a mismatch in the other phase is found",
        two_step,
        F.Typ.arrow(F.Typ.bool(), two_step),
        false,
      ),
    ],
  );
};

let normalize_tests = (
  "Typ.normalize",
  IdTagged.FreshGrammar.Typ.[
    test_case(
      "Type-level beta reduction",
      `Quick,
      () => {
        let ctx = Builtins.ctx_init(None);
        let ty =
          typ_param_ap(
            typ_fun(Var("a") |> TPat.temp, list(var("a"))),
            int(),
          );
        check(
          typ,
          "beta-normalized type application",
          list(int()),
          Typ.normalize(ctx, ty),
        );
      },
    ),
    test_case(
      "Parameterized alias application normalizes",
      `Quick,
      () => {
        let option_ty =
          typ_fun(
            Var("a") |> TPat.temp,
            sum([
              ConstructorMap.Variant(
                "None",
                ConstructorMap.empty_variant_ann,
                None,
              ),
              Variant(
                "Some",
                ConstructorMap.empty_variant_ann,
                Some(var("a")),
              ),
            ]),
          );
        let ctx =
          Ctx.extend_alias(
            Builtins.ctx_init(None),
            "Option",
            Id.invalid,
            ~typ_kind=TypKind.of_param_count(1),
            option_ty,
          );
        let normalized =
          Typ.normalize(ctx, typ_param_ap(var("Option"), int()));
        check(
          typ,
          "instantiated option",
          sum([
            ConstructorMap.Variant(
              "None",
              ConstructorMap.empty_variant_ann,
              None,
            ),
            Variant("Some", ConstructorMap.empty_variant_ann, Some(int())),
          ]),
          normalized,
        );
      },
    ),
    test_case(
      "Recursive parameterized alias exposes sum constructors",
      `Quick,
      () => {
        let list_name = "List";
        let param = Var("a") |> TPat.temp;
        let recursive_list_a = typ_param_ap(var(list_name), var("a"));
        let list_body =
          typ_fun(
            param,
            sum([
              ConstructorMap.Variant(
                "Nil",
                ConstructorMap.empty_variant_ann,
                None,
              ),
              Variant(
                "Cons",
                ConstructorMap.empty_variant_ann,
                Some(prod([var("a"), recursive_list_a])),
              ),
            ]),
          );
        let list_ty =
          Rec(Var(list_name) |> TPat.temp, list_body) |> Typ.temp;
        let ctx =
          Ctx.extend_alias(
            Builtins.ctx_init(None),
            list_name,
            Id.invalid,
            ~typ_kind=TypKind.of_param_count(1),
            list_ty,
          );
        let constructors =
          Typ.get_sum_constructors(
            ctx,
            typ_param_ap(var(list_name), int()),
          );
        check(
          Alcotest.bool,
          "recursive list constructors found",
          true,
          Option.is_some(constructors),
        );
      },
    ),
  ],
);

/* Type functions, recursive families and multi-binder quantifiers. */
let type_function_tests = {
  let parse = (src: string): Typ.t =>
    switch (
      Haz3lcore.Parser.to_segment(src, ~root=Typ)
      |> Option.map(~f=Haz3lcore.MakeTerm.for_projection)
    ) {
    | Some(Some(Typ(t))) => t
    | _ => Alcotest.failf("could not parse the type `%s`", src)
    };
  let ctx = Builtins.ctx_init(Some(Int));
  let consistent = (a, b) => Typ.is_consistent(ctx, parse(a), parse(b));
  /* `type NU(a) = + Nil + Cons(a, NU((Int, a)))`, as statics stores it */
  let nu = {
    let body = parse("+ Nil + Cons(a, NU((Int, a)))");
    Typ.fresh(
      Rec(
        TPat.fresh(Var("NU")),
        Typ.fresh(TypFun(TPat.fresh(Var("a")), body)),
      ),
    );
  };
  let nu_at = arg => Typ.fresh(TypParamAp(nu, parse(arg)));
  (
    "Typ.type_functions",
    [
      test_case("multi-binder poly meets up to renaming", `Quick, () =>
        check(
          bool,
          "consistent",
          true,
          consistent("poly a, b -> (a, b)", "poly c, d -> (c, d)"),
        )
      ),
      test_case("multi-binder poly binder order matters", `Quick, () =>
        check(
          bool,
          "inconsistent",
          false,
          consistent("poly a, b -> (a, b)", "poly c, d -> (d, c)"),
        )
      ),
      test_case("poly binder counts must agree", `Quick, () =>
        check(
          bool,
          "inconsistent",
          false,
          consistent("poly a, b -> a", "poly a -> a"),
        )
      ),
      test_case("multi-binder typfun meets up to renaming", `Quick, () =>
        check(
          bool,
          "consistent",
          true,
          consistent("typfun a, b -> (a, b)", "typfun x, y -> (x, y)"),
        )
      ),
      test_case("beta takes a TypTuple for a multi-binder typfun", `Quick, () =>
        check(
          typ,
          "reduced",
          parse("(Int, Bool)"),
          Typ.normalize(ctx, parse("(typfun a, b -> (a, b))(Int, Bool)")),
        )
      ),
      test_case("a single tuple argument is not two arguments", `Quick, () =>
        check(
          bool,
          "stuck",
          true,
          switch (
            Typ.weak_head_normalize(
              ctx,
              parse("(typfun a, b -> (a, b))((Int, Bool))"),
            ).
              term
          ) {
          | TypParamAp(_) => true
          | _ => false
          },
        )
      ),
      test_case("multi-binder substitution is simultaneous", `Quick, () =>
        check(
          typ,
          "(b, Int), not (Int, Int)",
          parse("(b, Int)"),
          Typ.subst_many(
            [parse("b"), parse("Int")],
            [TPat.fresh(Var("a")), TPat.fresh(Var("b"))],
            parse("(a, b)"),
          ),
        )
      ),
      test_case("canonicalize keeps an applied alias compact", `Quick, () =>
        check(
          string,
          "compact",
          "Option(Int)",
          Typ.pretty_print(Typ.canonicalize(ctx, parse("Option(Int)"))),
        )
      ),
      test_case("normalize expands an applied alias", `Quick, () =>
        check(
          bool,
          "a sum",
          true,
          switch (Typ.normalize(ctx, parse("Option(Int)")).term) {
          | Sum(_) => true
          | _ => false
          },
        )
      ),
      test_case("a recursive family at an argument unfolds once", `Quick, () =>
        check(
          bool,
          "Cons payload refers to the family at (Int, Bool)",
          true,
          switch (Typ.get_sum_constructors(ctx, nu_at("Bool"))) {
          | Some(sm) =>
            switch (ConstructorMap.get_entry("Cons", sm)) {
            | Some(Some({term: Prod([_, tail]), _})) =>
              Typ.fast_equal(tail, nu_at("(Int, Bool)"))
            | _ => false
            }
          | None => false
          },
        )
      ),
      test_case("a non-uniform family meets itself", `Quick, () =>
        check(
          bool,
          "consistent",
          true,
          Typ.is_consistent(ctx, nu_at("Bool"), nu_at("Bool")),
        )
      ),
      test_case(
        "a non-uniform family at different arguments: no meet, terminates",
        `Quick,
        () =>
        check(
          bool,
          "inconsistent",
          false,
          Typ.is_consistent(ctx, nu_at("Bool"), nu_at("Int")),
        )
      ),
      test_case("a family meets its own unfolding", `Quick, () =>
        check(
          bool,
          "consistent",
          true,
          switch (Typ.unfold_family(nu_at("Bool"))) {
          | Some(unfolded) =>
            Typ.is_consistent(ctx, nu_at("Bool"), unfolded)
          | None => false
          },
        )
      ),
      test_case("a non-contractive family does not unfold", `Quick, () =>
        check(
          bool,
          "no unfolding",
          true,
          Option.is_none(
            Typ.unfold_family(
              Typ.fresh(
                TypParamAp(
                  Typ.fresh(
                    Rec(
                      TPat.fresh(Var("L")),
                      Typ.fresh(
                        TypFun(TPat.fresh(Var("a")), parse("L((a, a))")),
                      ),
                    ),
                  ),
                  parse("Int"),
                ),
              ),
            ),
          ),
        )
      ),
    ],
  );
};

let tests = [
  meet_tests,
  type_function_tests,
  normalize_tests,
  meet_rec_binder_tests,
  meet_rec_tests,
  meet_out_of_phase_tests,
  fast_equal_tests,
  diff_tests,
  recursive_def_tests,
  unroll_tests,
];
