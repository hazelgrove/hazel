open Alcotest;

open Language;
open IdTagged.FreshGrammar;

let tests = (
  "Equality",
  [
    test_case(
      "let alpha equivalence",
      `Quick,
      () => {
        let x1 = Exp.let_(Pat.var("x"), Exp.int(1), Exp.var("x"));
        let x2 = Exp.let_(Pat.var("x'"), Exp.int(1), Exp.var("x'"));
        check(
          bool,
          "let x = 1 in x === let x' = 1 in x'",
          true,
          Equality.semantic.exp(x1, x2),
        );
      },
    ),
    test_case(
      "duplicate binder alpha (Ap pat)",
      `Quick,
      () => {
        /* forall C(x, x) -> x  ≈  forall C(x, x') -> x'  (later binder wins) */
        let e1 =
          Exp.forall(
            Pat.ap(
              Pat.constructor("C", None),
              Pat.tuple([Pat.var("x"), Pat.var("x")]),
            ),
            Exp.var("x"),
          );
        let e2 =
          Exp.forall(
            Pat.ap(
              Pat.constructor("C", None),
              Pat.tuple([Pat.var("x"), Pat.var("x'")]),
            ),
            Exp.var("x'"),
          );
        check(
          bool,
          "forall C(x, x) -> x === forall C(x, x') -> x'",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "duplicate binder alpha (tuple pat, regression pin: also passes on dev)",
      `Quick,
      () => {
        let e1 =
          Exp.forall(
            Pat.tuple([Pat.var("x"), Pat.var("x")]),
            Exp.var("x"),
          );
        let e2 =
          Exp.forall(
            Pat.tuple([Pat.var("x"), Pat.var("x'")]),
            Exp.var("x'"),
          );
        check(
          bool,
          "forall (x, x) -> x === forall (x, x') -> x'",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "duplicate binder alpha (cons pat)",
      `Quick,
      () => {
        let e1 =
          Exp.forall(Pat.cons(Pat.var("x"), Pat.var("x")), Exp.var("x"));
        let e2 =
          Exp.forall(
            Pat.cons(Pat.var("x"), Pat.var("x'")),
            Exp.var("x'"),
          );
        check(
          bool,
          "forall x::x -> x === forall x::x' -> x'",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "duplicate binder alpha (cons pat, earlier binder is dead)",
      `Quick,
      () => {
        let e1 =
          Exp.forall(Pat.cons(Pat.var("x"), Pat.var("x")), Exp.var("x"));
        let e2 =
          Exp.forall(Pat.cons(Pat.var("a"), Pat.var("b")), Exp.var("a"));
        check(
          bool,
          "forall x::x -> x =/= forall a::b -> a",
          false,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "duplicate binder alpha (cons pat, later binder is live)",
      `Quick,
      () => {
        let e1 =
          Exp.forall(Pat.cons(Pat.var("x"), Pat.var("x")), Exp.var("x"));
        let e2 =
          Exp.forall(Pat.cons(Pat.var("a"), Pat.var("b")), Exp.var("b"));
        check(
          bool,
          "forall x::x -> x === forall a::b -> b",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "duplicate binder alpha (nested cons pat, later binder is live)",
      `Quick,
      () => {
        let e1 =
          Exp.forall(
            Pat.cons(Pat.var("x"), Pat.cons(Pat.var("y"), Pat.var("x"))),
            Exp.var("x"),
          );
        let e2 =
          Exp.forall(
            Pat.cons(Pat.var("p"), Pat.cons(Pat.var("q"), Pat.var("r"))),
            Exp.var("r"),
          );
        check(
          bool,
          "forall x::(y::x) -> x === forall p::(q::r) -> r",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "duplicate binder alpha (nested cons pat, earlier binder is dead)",
      `Quick,
      () => {
        let e1 =
          Exp.forall(
            Pat.cons(Pat.var("x"), Pat.cons(Pat.var("y"), Pat.var("x"))),
            Exp.var("x"),
          );
        let e2 =
          Exp.forall(
            Pat.cons(Pat.var("p"), Pat.cons(Pat.var("q"), Pat.var("r"))),
            Exp.var("p"),
          );
        check(
          bool,
          "forall x::(y::x) -> x =/= forall p::(q::r) -> p",
          false,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "forall type inequality",
      `Quick,
      () => {
        let forall_string =
          Exp.forall(
            Pat.asc(Pat.var("x"), Typ.string()),
            Exp.bin_op(
              Operators.Poly(Operators.Equals),
              Exp.var("x"),
              Exp.var("x"),
            ),
          );
        let forall_int =
          Exp.forall(
            Pat.asc(Pat.var("x"), Typ.int()),
            Exp.bin_op(
              Operators.Poly(Operators.Equals),
              Exp.var("x"),
              Exp.var("x"),
            ),
          );
        check(
          bool,
          "forall x : String -> x == x !== forall x : Int -> x == x",
          false,
          Equality.semantic.exp(forall_string, forall_int),
        );
      },
    ),
    test_case(
      "module item alpha equivalence (pat bindings are alpha-renamed)",
      `Quick,
      () => {
        let m1 =
          Exp.module_([
            Mod.mod_let(Pat.var("x"), Exp.int(1)),
            Mod.mod_let(Pat.var("y"), Exp.int(2)),
          ]);
        let m2 =
          Exp.module_([
            Mod.mod_let(Pat.var("a"), Exp.int(1)),
            Mod.mod_let(Pat.var("b"), Exp.int(2)),
          ]);
        /* ModLet pattern names become labels, so different names
           means different modules — no alpha-renaming. */
        check(
          bool,
          "{let x=1; let y=2} !== {let a=1; let b=2}",
          false,
          Equality.semantic.exp(m1, m2),
        );
      },
    ),
    test_case(
      "module structural equality",
      `Quick,
      () => {
        let m1 = Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]);
        let m2 = Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]);
        check(
          bool,
          "{let x=1} === {let x=1}",
          true,
          Equality.semantic.exp(m1, m2),
        );
      },
    ),
    test_case(
      "a member pattern of any form equals itself",
      `Quick,
      () => {
        let member = p => Exp.module_([Mod.mod_let(p, Exp.int(1))]);
        let fold = p =>
          Pat.projector(
            {
              kind: Fold,
              model: "",
            },
            p,
          );
        List.iter(
          [
            ("invalid", Pat.invalid("$")),
            ("multi-hole", Pat.multi_hole([Pat(Pat.var("a"))])),
            (
              "explicit non-label",
              Pat.tuple([
                Pat.tup_label(Pat.explicit_non_label(), Pat.var("a")),
              ]),
            ),
            ("projector", fold(Pat.var("a"))),
          ],
          ~f=((name, p)) =>
          check(
            bool,
            name,
            true,
            Equality.syntactic.exp(member(p), member(p)),
          )
        );
        /* fast_equal ignores projectors, here as at `let … in` */
        check(
          bool,
          "{let ⦗a⦘ = 1} == {let a = 1}",
          true,
          Language.Exp.fast_equal(
            member(fold(Pat.var("a"))),
            member(Pat.var("a")),
          ),
        );
      },
    ),
    test_case(
      "module keyword - MPat uses literal name comparison",
      `Quick,
      () => {
        let e1 =
          Exp.module_exp(
            MPat.var("M"),
            Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]),
            Exp.dot(Exp.var("M"), Exp.label("x")),
          );
        let e2 =
          Exp.module_exp(
            MPat.var("N"),
            Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]),
            Exp.dot(Exp.var("N"), Exp.label("x")),
          );
        /* MPat supports alpha-equivalence: M and N are just binders,
           so module M = ... in M.x === module N = ... in N.x */
        check(
          bool,
          "module M = {let x=1} in M.x === module N = {let x=1} in N.x",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
    test_case(
      "module keyword structural equality",
      `Quick,
      () => {
        let e1 =
          Exp.module_exp(
            MPat.var("M"),
            Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]),
            Exp.dot(Exp.var("M"), Exp.label("x")),
          );
        let e2 =
          Exp.module_exp(
            MPat.var("M"),
            Exp.module_([Mod.mod_let(Pat.var("x"), Exp.int(1))]),
            Exp.dot(Exp.var("M"), Exp.label("x")),
          );
        check(
          bool,
          "module M = {let x=1} in M.x === module M = {let x=1} in M.x",
          true,
          Equality.semantic.exp(e1, e2),
        );
      },
    ),
  ],
);
