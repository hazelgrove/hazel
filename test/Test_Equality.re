open Alcotest;

open Language;
open IdTagged.FreshGrammar;

/* Two terms that differ only in something printing loses are equal under
   `printed` and not under `syntactic`. */
let printing_loses = (msg, equal: Equality.equality => bool) => {
  check(bool, msg ++ " under printed", true, equal(Equality.printed));
  check(bool, msg ++ " under syntactic", false, equal(Equality.syntactic));
};

let tests = (
  "Equality",
  [
    test_case(
      "Printed: Nat, SInt and Int literals and operators are equal",
      `Quick,
      () => {
        let one_plus_one = (op: Operators.op_bin, one) =>
          Exp.bin_op(op, one, Exp.int(1));
        printing_loses("1 as a Nat ≈ 1 as an Int", eq =>
          eq.exp(Exp.nat(Bigint.of_int(1)), Exp.int(1))
        );
        printing_loses("1 as an SInt ≈ 1 as an Int", eq =>
          eq.exp(Exp.sint(1), Exp.int(1))
        );
        printing_loses("Nat + ≈ Int +", eq =>
          eq.exp(
            one_plus_one(Nat(Plus), Exp.int(1)),
            one_plus_one(Int(Plus), Exp.int(1)),
          )
        );
        printing_loses("SInt - ≈ Int -", eq =>
          eq.exp(
            Exp.un_op(SInt(Minus), Exp.int(1)),
            Exp.un_op(Int(Minus), Exp.int(1)),
          )
        );
        printing_loses("pattern 1 as a Nat ≈ 1 as an Int", eq =>
          eq.pat(Pat.nat(Bigint.of_int(1)), Pat.int(1))
        );
      },
    ),
    test_case("Printed: a builtin equals the variable of its name", `Quick, () =>
      printing_loses("BuiltinFun(sin) ≈ sin", eq =>
        eq.exp(Exp.builtin_fun("sin"), Exp.var("sin"))
      )
    ),
    test_case(
      "Printed: an explicit nonlabel equals an underscore",
      `Quick,
      () => {
        let nonlabel = Language.Exp.fresh(ExplicitNonlabel);
        printing_loses("ExplicitNonlabel ≈ Deferral", eq =>
          eq.exp(nonlabel, Exp.deferral(OutsideAp))
        );
        printing_loses("pattern ExplicitNonlabel ≈ Wild", eq =>
          eq.pat(Language.Pat.fresh(ExplicitNonlabel), Pat.wild())
        );
      },
    ),
    test_case(
      "Printed: a bare labeled field equals its one-tuple",
      `Quick,
      () => {
        printing_loses("a=1 ≈ (a=1)", eq => {
          let field = Exp.tup_label(Exp.label("a"), Exp.int(1));
          eq.exp(field, Exp.tuple([field]));
        });
        printing_loses("pattern a=x ≈ (a=x)", eq => {
          let field = Pat.tup_label(Pat.label("a"), Pat.var("x"));
          eq.pat(field, Pat.tuple([field]));
        });
        printing_loses("type a=Int ≈ (a=Int)", eq => {
          let field = Typ.tup_label(Typ.label("a"), Typ.int());
          eq.typ(field, Typ.prod([field]));
        });
        printing_loses("type _=() ≈ (_=())", eq => {
          let field =
            Typ.tup_label(
              Language.Typ.fresh(ExplicitNonlabel),
              Typ.prod([]),
            );
          eq.typ(field, Typ.prod([field]));
        });
      },
    ),
    test_case(
      "Printed: a pattern's unlabeled field equals its `_=` form", `Quick, () =>
      printing_loses("pattern (_=x, y) ≈ (x, y)", eq =>
        eq.pat(
          Pat.tuple([
            Pat.tup_label(
              Language.Pat.fresh(ExplicitNonlabel),
              Pat.var("x"),
            ),
            Pat.var("y"),
          ]),
          Pat.tuple([Pat.var("x"), Pat.var("y")]),
        )
      )
    ),
    test_case(
      "Printed: a sum's bad entry of a name equals the variant", `Quick, () =>
      printing_loses("+ a as a bad entry ≈ + a as a variant", eq =>
        eq.typ(
          Typ.sum([BadEntry(Typ.var("a"))]),
          Typ.sum([Variant("a", ConstructorMap.empty_variant_ann, None)]),
        )
      )
    ),
    test_case(
      "Printed: an internal unknown type in a module type item is a hole",
      `Quick,
      () => {
        let module_of = unknown =>
          Exp.module_([Mod.mod_type(TPat.var("T"), Typ.unknown(unknown))]);
        printing_loses("{ type T = <internal> } ≈ { type T = ? }", eq =>
          eq.exp(module_of(Internal), module_of(Hole(EmptyHole)))
        );
      },
    ),
    /* A module item's pattern compares form by form, labels included. */
    test_case(
      "A module's labeled let binder equals itself",
      `Quick,
      () => {
        let m =
          Exp.module_([
            Mod.mod_let(
              Pat.tuple([Pat.tup_label(Pat.label("a"), Pat.var("x"))]),
              Exp.int(1),
            ),
          ]);
        check(
          bool,
          "{ let (a=x) = 1 } === itself",
          true,
          Equality.semantic.exp(m, m),
        );
      },
    ),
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
