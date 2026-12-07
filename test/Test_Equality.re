open Alcotest;

open Language;
open IdTagged.FreshGrammar;

/* Two terms that differ only in something printing loses are equal under
   `printed` and not under `syntactic`. */
let printing_loses = (msg, equal: Equality.equality => bool) => {
  check(bool, msg ++ " under printed", true, equal(Equality.printed));
  check(bool, msg ++ " under syntactic", false, equal(Equality.syntactic));
};

/* A module whose single item is `let <p> = 1`. */
let mod_with = p => Exp.module_([Mod.mod_let(p, Exp.int(1))]);
/* The pattern `(l=x)`. */
let label_pat = (l, x) =>
  Pat.tuple([Pat.tup_label(Pat.label(l), Pat.var(x))]);

let tests = (
  "Equality",
  [
    test_case(
      "Printed: Nat, SInt and Int literals and operators are equal",
      `Quick,
      () => {
        printing_loses("1 as a Nat ≈ 1 as an Int", eq =>
          eq.exp(Exp.nat(Bigint.of_int(1)), Exp.int(1))
        );
        printing_loses("1 as an SInt ≈ 1 as an Int", eq =>
          eq.exp(Exp.sint(1), Exp.int(1))
        );
        printing_loses("Nat + ≈ Int +", eq =>
          eq.exp(
            Exp.bin_op(Nat(Plus), Exp.nat(Bigint.of_int(1)), Exp.int(1)),
            Exp.bin_op(Int(Plus), Exp.int(1), Exp.int(1)),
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
    test_case(
      "Printed: the lost distinctions stay distinct otherwise",
      `Quick,
      () => {
        let differ = (msg, e1, e2) =>
          check(bool, msg, false, Equality.printed.exp(e1, e2));
        differ(
          "Float(+) vs Int(+)",
          Exp.bin_op(Float(Plus), Exp.float(1.), Exp.float(1.)),
          Exp.bin_op(Int(Plus), Exp.int(1), Exp.int(1)),
        );
        differ(
          "Nat(3) vs Float(3.)",
          Exp.nat(Bigint.of_int(3)),
          Exp.float(3.),
        );
        differ(
          "BuiltinFun(sin) vs Var(cos)",
          Exp.builtin_fun("sin"),
          Exp.var("cos"),
        );
        check(
          bool,
          "+ a vs + b",
          false,
          Equality.printed.typ(
            Typ.sum([BadEntry(Typ.var("a"))]),
            Typ.sum([BadEntry(Typ.var("b"))]),
          ),
        );
      },
    ),
    test_case(
      "Printed: a bound variable is not the builtin of its name",
      `Quick,
      () => {
        /* fun sin -> sin  vs  fun x -> <builtin sin>, with alpha equivalence on */
        let eq =
          Equality.equality({
            ...Equality.semantic_settings,
            builtins_as_vars: true,
          });
        check(
          bool,
          "bound sin is not the builtin",
          false,
          eq.exp(
            Exp.fn(Pat.var("sin"), Exp.var("sin"), None, None),
            Exp.fn(Pat.var("x"), Exp.builtin_fun("sin"), None, None),
          ),
        );
        check(
          bool,
          "free sin is the builtin",
          true,
          eq.exp(Exp.var("sin"), Exp.builtin_fun("sin")),
        );
      },
    ),
    test_case(
      "Semantic: a pattern's `_=` field equals the bare pattern",
      `Quick,
      () => {
        let labeled =
          Pat.tuple([
            Pat.tup_label(
              Language.Pat.fresh(ExplicitNonlabel),
              Pat.var("x"),
            ),
            Pat.var("y"),
          ]);
        let bare = Pat.tuple([Pat.var("x"), Pat.var("y")]);
        check(
          bool,
          "let (_=x, y) = 1 in x === let (x, y) = 1 in x",
          true,
          Equality.semantic.exp(
            Exp.let_(labeled, Exp.int(1), Exp.var("x")),
            Exp.let_(bare, Exp.int(1), Exp.var("x")),
          ),
        );
        check(
          bool,
          "{ let (_=x, y) = 1 } === { let (x, y) = 1 }",
          true,
          Equality.semantic.exp(
            Exp.module_([Mod.mod_let(labeled, Exp.int(1))]),
            Exp.module_([Mod.mod_let(bare, Exp.int(1))]),
          ),
        );
        check(
          bool,
          "syntactic still tells them apart",
          false,
          Equality.syntactic.exp(
            Exp.let_(labeled, Exp.int(1), Exp.var("x")),
            Exp.let_(bare, Exp.int(1), Exp.var("x")),
          ),
        );
      },
    ),
    test_case(
      "Printed: a module's let binder loses the same things as a pattern",
      `Quick,
      () => {
        let module_let = p => Exp.module_([Mod.mod_let(p, Exp.int(1))]);
        printing_loses("{ let (_=x, y) } ≈ { let (x, y) }", eq =>
          eq.exp(
            module_let(
              Pat.tuple([
                Pat.tup_label(
                  Language.Pat.fresh(ExplicitNonlabel),
                  Pat.var("x"),
                ),
                Pat.var("y"),
              ]),
            ),
            module_let(Pat.tuple([Pat.var("x"), Pat.var("y")])),
          )
        );
        printing_loses("{ let a=x } ≈ { let (a=x) }", eq => {
          let field = Pat.tup_label(Pat.label("a"), Pat.var("x"));
          eq.exp(module_let(field), module_let(Pat.tuple([field])));
        });
        printing_loses("{ let _ } ≈ { let <ExplicitNonlabel> }", eq =>
          eq.exp(
            module_let(Pat.wild()),
            module_let(Language.Pat.fresh(ExplicitNonlabel)),
          )
        );
      },
    ),
    /* A module item's pattern compares form by form. Each case builds two
       separate terms, so equality cannot come from sharing a value or an id. */
    test_case(
      "A module's labeled let binder equals an identical one",
      `Quick,
      () => {
        let m = () => mod_with(label_pat("a", "x"));
        check(bool, "syntactic", true, Equality.syntactic.exp(m(), m()));
        check(bool, "semantic", true, Equality.semantic.exp(m(), m()));
      },
    ),
    test_case(
      "A module let binder compares labels and names literally",
      `Quick,
      () => {
        let both = (msg, expected, p1, p2) => {
          check(
            bool,
            msg ++ " (syntactic)",
            expected,
            Equality.syntactic.exp(mod_with(p1()), mod_with(p2())),
          );
          check(
            bool,
            msg ++ " (semantic)",
            expected,
            Equality.semantic.exp(mod_with(p1()), mod_with(p2())),
          );
        };
        let nonlabel = () =>
          Pat.tuple([
            Pat.tup_label(Pat.explicit_non_label(), Pat.var("x")),
          ]);
        both(
          "(a=x) vs (b=x)",
          false,
          () => label_pat("a", "x"),
          () => label_pat("b", "x"),
        );
        both(
          "(a=x) vs (a=y)",
          false,
          () => label_pat("a", "x"),
          () => label_pat("a", "y"),
        );
        both("_=x vs _=x", true, nonlabel, nonlabel);
        both("_=x vs (a=x)", false, nonlabel, () => label_pat("a", "x"));
        both("hole vs hole", true, Pat.empty_hole, Pat.empty_hole);
      },
    ),
    test_case(
      "A module let binder's invalid tokens and multiholes",
      `Quick,
      () => {
        let eq = (settings: Equality.equality, p1, p2) =>
          settings.exp(mod_with(p1), mod_with(p2));
        check(
          bool,
          "same invalid token, syntactic",
          true,
          eq(Equality.syntactic, Pat.invalid("1x"), Pat.invalid("1x")),
        );
        check(
          bool,
          "different invalid tokens, syntactic",
          false,
          eq(Equality.syntactic, Pat.invalid("1x"), Pat.invalid("2y")),
        );
        check(
          bool,
          "different invalid tokens, semantic (unknown provenance ignored)",
          true,
          eq(Equality.semantic, Pat.invalid("1x"), Pat.invalid("2y")),
        );
        check(
          bool,
          "hole vs invalid, syntactic",
          false,
          eq(Equality.syntactic, Pat.empty_hole(), Pat.invalid("1x")),
        );
        check(
          bool,
          "hole vs invalid, semantic",
          true,
          eq(Equality.semantic, Pat.empty_hole(), Pat.invalid("1x")),
        );
        let mh = n =>
          Pat.multi_hole(List.init(n, ~f=_ => Grammar.Exp(Exp.int(1))));
        check(
          bool,
          "same multihole, syntactic",
          true,
          eq(Equality.syntactic, mh(2), mh(2)),
        );
        check(
          bool,
          "multihole lengths differ, syntactic",
          false,
          eq(Equality.syntactic, mh(1), mh(2)),
        );
        check(
          bool,
          "multihole lengths differ, semantic (unknown provenance ignored)",
          true,
          eq(Equality.semantic, mh(1), mh(2)),
        );
      },
    ),
    test_case(
      "A module let binder's projectors",
      `Quick,
      () => {
        let proj = (model, p) =>
          Pat.projector(
            {
              kind: ProjectorKind.Fold,
              model,
            },
            p,
          );
        let eq = (settings: Equality.equality, p1, p2) =>
          settings.exp(mod_with(p1), mod_with(p2));
        check(
          bool,
          "same projector data, syntactic",
          true,
          eq(
            Equality.syntactic,
            proj("m", Pat.var("x")),
            proj("m", Pat.var("x")),
          ),
        );
        check(
          bool,
          "different projector data, syntactic",
          false,
          eq(
            Equality.syntactic,
            proj("m", Pat.var("x")),
            proj("n", Pat.var("x")),
          ),
        );
        check(
          bool,
          "projector vs bare pattern, syntactic",
          false,
          eq(Equality.syntactic, proj("m", Pat.var("x")), Pat.var("x")),
        );
        check(
          bool,
          "projector vs bare pattern, semantic (projectors ignored)",
          true,
          eq(Equality.semantic, proj("m", Pat.var("x")), Pat.var("x")),
        );
        check(
          bool,
          "different projector data, semantic (projectors ignored)",
          true,
          eq(
            Equality.semantic,
            proj("m", Pat.var("x")),
            proj("n", Pat.var("x")),
          ),
        );
      },
    ),
    test_case(
      "A signature's labeled let item compares like a module item",
      `Quick,
      () => {
        let sig_ty = p =>
          Language.Typ.temp(Sig([Language.Sig.temp(SigLet(p))]));
        let eq = (settings: Equality.equality, p1, p2) =>
          settings.typ(sig_ty(p1), sig_ty(p2));
        check(
          bool,
          "(a=x) vs (a=x)",
          true,
          eq(Equality.semantic, label_pat("a", "x"), label_pat("a", "x")),
        );
        check(
          bool,
          "(a=x) vs (b=x)",
          false,
          eq(Equality.semantic, label_pat("a", "x"), label_pat("b", "x")),
        );
      },
    ),
    test_case(
      "A module let binder's ascription is skipped when ascriptions are ignored",
      `Quick,
      () => {
        let asc = () => Pat.asc(Pat.var("x"), Typ.int());
        let bare = () => Pat.var("x");
        check(
          bool,
          "x : Int vs x, ignoring ascriptions",
          true,
          Equality.ignoring_ascriptions.exp(
            mod_with(asc()),
            mod_with(bare()),
          ),
        );
        check(
          bool,
          "x : Int vs x, semantic",
          false,
          Equality.semantic.exp(mod_with(asc()), mod_with(bare())),
        );
      },
    ),
    test_case(
      "A module let binder's constructor argument types compare",
      `Quick,
      () => {
        let c = t => Pat.constructor("C", Some(Some(t())));
        check(
          bool,
          "C : Int vs C : Int",
          true,
          Equality.semantic.exp(
            mod_with(c(Typ.int)),
            mod_with(c(Typ.int)),
          ),
        );
        check(
          bool,
          "C : Int vs C : String",
          false,
          Equality.semantic.exp(
            mod_with(c(Typ.int)),
            mod_with(c(Typ.string)),
          ),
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
