open Alcotest;

open Language;
open IdTagged.FreshGrammar;

/* The same comparison with its two sides swapped. */
let flip = (eq: Equality.equality): Equality.equality => {
  exp: (a, b) => eq.exp(b, a),
  pat: (a, b) => eq.pat(b, a),
  typ: (a, b) => eq.typ(b, a),
  tpat: (a, b) => eq.tpat(b, a),
  rul: (a, b) => eq.rul(b, a),
  mod_: (a, b) => eq.mod_(b, a),
  sig_: (a, b) => eq.sig_(b, a),
  mpat: (a, b) => eq.mpat(b, a),
  any: (a, b) => eq.any(b, a),
};

/* Two terms that differ only in something printing loses are equal under
   `printed`, whichever comes first, and not under `syntactic`. */
let printing_loses = (msg, equal: Equality.equality => bool) => {
  check(bool, msg ++ " under printed", true, equal(Equality.printed));
  check(
    bool,
    msg ++ " under printed, flipped",
    true,
    equal(flip(Equality.printed)),
  );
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
        printing_loses("SInt + ≈ Int +", eq =>
          eq.exp(
            Exp.bin_op(SInt(Plus), Exp.int(1), Exp.int(1)),
            Exp.bin_op(Int(Plus), Exp.int(1), Exp.int(1)),
          )
        );
        printing_loses("Nat - ≈ Int -", eq =>
          eq.exp(
            Exp.un_op(Nat(Minus), Exp.int(1)),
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
      "Printed: a sum's bad entry that is not a name stays a bad entry",
      `Quick,
      () => {
        let bad = t => Typ.sum([BadEntry(t)]);
        let a = () => Typ.var("a");
        let variant =
          Typ.sum([Variant("a", ConstructorMap.empty_variant_ann, None)]);
        List.iter(
          [
            ("?", Typ.unknown(Hole(EmptyHole))),
            ("Int", Typ.int()),
            ("[a]", Typ.list(a())),
            ("a -> a", Typ.arrow(a(), a())),
            ("(a, a)", Typ.prod([a(), a()])),
            ("+ a", bad(a())),
            ("a=a", Typ.tup_label(Typ.label("a"), a())),
            ("rec a -> a", Typ.rec_(TPat.var("a"), a())),
            ("poly a -> a", Typ.poly(TPat.var("a"), a())),
          ],
          ~f=((msg, t)) => {
            check(
              bool,
              msg ++ " is not the variant a",
              false,
              Equality.printed.typ(bad(t), variant),
            );
            check(
              bool,
              msg ++ " is itself",
              true,
              Equality.printed.typ(bad(t), bad(t)),
            );
          },
        );
        printing_loses("+ (a) as a bad entry ≈ + a as a variant", eq =>
          eq.typ(bad(Typ.parens(a())), variant)
        );
      },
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
          "Float(-) vs Int(-)",
          Exp.un_op(Float(Minus), Exp.int(1)),
          Exp.un_op(Int(Minus), Exp.int(1)),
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
        /* fun sin -> <builtin sin>  vs  fun x -> sin: the binder on the
           builtin's side cannot capture it. */
        let builtin_under_sin =
          Exp.fn(Pat.var("sin"), Exp.builtin_fun("sin"), None, None);
        let free_sin = Exp.fn(Pat.var("x"), Exp.var("sin"), None, None);
        check(
          bool,
          "a binder over the builtin does not matter",
          true,
          eq.exp(builtin_under_sin, free_sin),
        );
        check(
          bool,
          "nor on the other side",
          true,
          eq.exp(free_sin, builtin_under_sin),
        );
      },
    ),
    test_case(
      "Printed: a builtin under a binder of its name equals the variable",
      `Quick,
      () => {
        /* Both print as `fun x -> x`. */
        let fun_x = body => Exp.fn(Pat.var("x"), body, None, None);
        printing_loses("fun x -> <builtin x> ≈ fun x -> x", eq =>
          eq.exp(fun_x(Exp.builtin_fun("x")), fun_x(Exp.var("x")))
        );
        printing_loses("fun x -> x ≈ fun x -> <builtin x>", eq =>
          eq.exp(fun_x(Exp.var("x")), fun_x(Exp.builtin_fun("x")))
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
          Equality.semantic.exp(mod_with(labeled), mod_with(bare)),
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
        printing_loses("{ let (_=x, y) } ≈ { let (x, y) }", eq =>
          eq.exp(
            mod_with(
              Pat.tuple([
                Pat.tup_label(
                  Language.Pat.fresh(ExplicitNonlabel),
                  Pat.var("x"),
                ),
                Pat.var("y"),
              ]),
            ),
            mod_with(Pat.tuple([Pat.var("x"), Pat.var("y")])),
          )
        );
        printing_loses("{ let a=x } ≈ { let (a=x) }", eq => {
          let field = Pat.tup_label(Pat.label("a"), Pat.var("x"));
          eq.exp(mod_with(field), mod_with(Pat.tuple([field])));
        });
        printing_loses("{ let _ } ≈ { let <ExplicitNonlabel> }", eq =>
          eq.exp(
            mod_with(Pat.wild()),
            mod_with(Language.Pat.fresh(ExplicitNonlabel)),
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
        /* fast_equal ignores projectors, here as at `let … in` */
        check(
          bool,
          "projector vs bare pattern, fast_equal",
          true,
          Language.Exp.fast_equal(
            mod_with(proj("m", Pat.var("x"))),
            mod_with(Pat.var("x")),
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
    test_case(
      "annotation-aware equality across sorts (Exp, Pat, Typ, Mod, Sig, Any, Drv)",
      `Quick,
      () => {
        let parse_completed = (src: string): Language.Exp.t =>
          switch (Haz3lcore.Parser.to_segment(src, ~root=Exp)) {
          | Some(seg) =>
            let result =
              Haz3lcore.CanonicalCompletion.complete_segment_deep(
                ~sort=Sort.Exp,
                seg,
              );
            let masks =
              Haz3lcore.CanonicalCompletion.masks_of_records(
                result.shard_records,
              );
            Haz3lcore.MakeTerm.go_impl(~masks, result.completed_seg).term;
          | None => Alcotest.fail("parse failed: " ++ src)
          };

        let has_masks = (any: Language.Any.t): bool =>
          !
            Util.Id.Map.is_empty(
              Haz3lcore.ExpToSegment.collect_shard_masks(any),
            );

        let check_completion_gate
            :
                'a.
                (
                  ~label: string,
                  ~blind_eq: ('a, 'a) => bool,
                  ~aware_eq: ('a, 'a) => bool,
                  ~to_any: 'a => Language.Any.t,
                  ~incomplete_1: 'a,
                  ~incomplete_2: 'a,
                  ~completed: 'a
                ) =>
                unit
               =
            (
              ~label,
              ~blind_eq,
              ~aware_eq,
              ~to_any,
              ~incomplete_1,
              ~incomplete_2,
              ~completed,
            ) => {
          check(
            bool,
            label ++ ": incomplete carries a mask",
            true,
            has_masks(to_any(incomplete_1)),
          );
          check(
            bool,
            label ++ ": completed has no mask",
            false,
            has_masks(to_any(completed)),
          );
          check(
            bool,
            label ++ ": annotation-blind fast_equal misses completion",
            true,
            blind_eq(incomplete_1, completed),
          );
          check(
            bool,
            label ++ ": annotation-aware equality detects completion",
            false,
            aware_eq(incomplete_1, completed),
          );
          check(
            bool,
            label ++ ": unchanged incomplete term still compares equal",
            true,
            aware_eq(incomplete_1, incomplete_2),
          );
          check(
            bool,
            label ++ ": unchanged completed term still compares equal",
            true,
            aware_eq(completed, completed),
          );
          let saved = Util.Calc.Calculated(incomplete_1);
          check(
            bool,
            label ++ ": Calc.set reuses unchanged term",
            false,
            Util.Calc.is_new(
              Util.Calc.set(~eq=aware_eq, incomplete_2, saved),
            ),
          );
          check(
            bool,
            label ++ ": Calc.set invalidates on tile completion",
            true,
            Util.Calc.is_new(Util.Calc.set(~eq=aware_eq, completed, saved)),
          );
        };

        let first_typ = (e: Language.Exp.t): Language.Typ.t => {
          let found = ref(None);
          let _ =
            Language.Exp.map_term(
              ~f_typ=
                (continue, t) => {
                  if (Option.is_none(found^)) {
                    found := Some(t);
                  };
                  continue(t);
                },
              e,
            );
          Option.value_exn(found^);
        };
        let first_mod = (e: Language.Exp.t): Language.Mod.t => {
          let found = ref(None);
          let _ =
            Language.Exp.map_term(
              ~f_mod=
                (continue, m) => {
                  if (Option.is_none(found^)) {
                    found := Some(m);
                  };
                  continue(m);
                },
              e,
            );
          Option.value_exn(found^);
        };
        let first_sig = (e: Language.Exp.t): Language.Sig.t => {
          let found = ref(None);
          let _ =
            Language.Exp.map_term(
              ~f_sig=
                (continue, s) => {
                  if (Option.is_none(found^)) {
                    found := Some(s);
                  };
                  continue(s);
                },
              e,
            );
          Option.value_exn(found^);
        };

        /* Exp: completing `)` in `Water(5` and `(5` */
        check_completion_gate(
          ~label="Exp (Water(5 -> Water(5))",
          ~blind_eq=Language.Exp.fast_equal,
          ~aware_eq=Language.Exp.fast_equal_with_annotations,
          ~to_any=e => Exp(e),
          ~incomplete_1=parse_completed("Water(5"),
          ~incomplete_2=parse_completed("Water(5"),
          ~completed=parse_completed("Water(5)"),
        );
        check_completion_gate(
          ~label="Exp ((5 -> (5))",
          ~blind_eq=Language.Exp.fast_equal,
          ~aware_eq=Language.Exp.fast_equal_with_annotations,
          ~to_any=e => Exp(e),
          ~incomplete_1=parse_completed("(5"),
          ~incomplete_2=parse_completed("(5"),
          ~completed=parse_completed("(5)"),
        );

        /* Pat: completing `)` in `Water(x` (exact InductionCase pipeline)
           and `]` in `[x` */
        let pat_ap_inc1 = ProofHacks.exp_to_pat(parse_completed("Water(x"));
        let pat_ap_inc2 = ProofHacks.exp_to_pat(parse_completed("Water(x"));
        let pat_ap_done = ProofHacks.exp_to_pat(parse_completed("Water(x)"));
        check_completion_gate(
          ~label="Pat (Water(x -> Water(x))",
          ~blind_eq=Language.Pat.fast_equal,
          ~aware_eq=Language.Pat.fast_equal_with_annotations,
          ~to_any=p => Pat(p),
          ~incomplete_1=pat_ap_inc1,
          ~incomplete_2=pat_ap_inc2,
          ~completed=pat_ap_done,
        );
        let pat_list_inc1 = ProofHacks.exp_to_pat(parse_completed("[x"));
        let pat_list_inc2 = ProofHacks.exp_to_pat(parse_completed("[x"));
        let pat_list_done = ProofHacks.exp_to_pat(parse_completed("[x]"));
        check_completion_gate(
          ~label="Pat ([x -> [x])",
          ~blind_eq=Language.Pat.fast_equal,
          ~aware_eq=Language.Pat.fast_equal_with_annotations,
          ~to_any=p => Pat(p),
          ~incomplete_1=pat_list_inc1,
          ~incomplete_2=pat_list_inc2,
          ~completed=pat_list_done,
        );

        /* Typ: completing `]` in `[Int` and `)` in `(Int` (InductionStep gate;
           Typ.fast_equal has ignore_parens:true so `(Int` tests parens masks too) */
        let typ_list_inc1 = first_typ(parse_completed("1 : [Int"));
        let typ_list_inc2 = first_typ(parse_completed("1 : [Int"));
        let typ_list_done = first_typ(parse_completed("1 : [Int]"));
        check_completion_gate(
          ~label="Typ ([Int -> [Int])",
          ~blind_eq=Language.Typ.fast_equal,
          ~aware_eq=Language.Typ.fast_equal_with_annotations,
          ~to_any=t => Typ(t),
          ~incomplete_1=typ_list_inc1,
          ~incomplete_2=typ_list_inc2,
          ~completed=typ_list_done,
        );
        let typ_paren_inc1 = first_typ(parse_completed("1 : (Int"));
        let typ_paren_inc2 = first_typ(parse_completed("1 : (Int"));
        let typ_paren_done = first_typ(parse_completed("1 : (Int)"));
        check_completion_gate(
          ~label="Typ ((Int -> (Int))",
          ~blind_eq=Language.Typ.fast_equal,
          ~aware_eq=Language.Typ.fast_equal_with_annotations,
          ~to_any=t => Typ(t),
          ~incomplete_1=typ_paren_inc1,
          ~incomplete_2=typ_paren_inc2,
          ~completed=typ_paren_done,
        );

        /* Mod: completing `]` in `{ let x = [1 }` */
        let mod_inc1 = first_mod(parse_completed("{ let x = [1 }"));
        let mod_inc2 = first_mod(parse_completed("{ let x = [1 }"));
        let mod_done = first_mod(parse_completed("{ let x = [1] }"));
        check_completion_gate(
          ~label="Mod ({ let x = [1 } -> { let x = [1] })",
          ~blind_eq=Language.Mod.fast_equal,
          ~aware_eq=Language.Mod.fast_equal_with_annotations,
          ~to_any=m => Mod(m),
          ~incomplete_1=mod_inc1,
          ~incomplete_2=mod_inc2,
          ~completed=mod_done,
        );

        /* Sig: completing `]` in `module M : { let x : [Int } = ...` */
        let sig_inc1 =
          first_sig(
            parse_completed(
              "module M : { let x : [Int } = { let x = [] } in M",
            ),
          );
        let sig_inc2 =
          first_sig(
            parse_completed(
              "module M : { let x : [Int } = { let x = [] } in M",
            ),
          );
        let sig_done =
          first_sig(
            parse_completed(
              "module M : { let x : [Int] } = { let x = [] } in M",
            ),
          );
        check_completion_gate(
          ~label="Sig (let x : [Int -> let x : [Int])",
          ~blind_eq=Language.Sig.fast_equal,
          ~aware_eq=Language.Sig.fast_equal_with_annotations,
          ~to_any=s => Sig(s),
          ~incomplete_1=sig_inc1,
          ~incomplete_2=sig_inc2,
          ~completed=sig_done,
        );

        /* Any: generic entry point */
        check(
          bool,
          "Any: detects Pat mask completion",
          false,
          Language.Any.fast_equal_with_annotations(
            Pat(pat_ap_inc1),
            Pat(pat_ap_done),
          ),
        );
        check(
          bool,
          "Any: unchanged Pat still equal",
          true,
          Language.Any.fast_equal_with_annotations(
            Pat(pat_ap_inc1),
            Pat(pat_ap_inc2),
          ),
        );

        /* Drv.Exp: derivation sort mask completion */
        let drv_mask: IdTagged.IdTag.incomplete_mask = {
          present: [0],
          prefixes: [],
        };
        let mk_drv = (~incomplete): Drv.Exp.t => {
          let inner: Drv.Exp.term = Var("x");
          let term: Drv.Exp.term = Parens(Drv.Exp.fresh(inner));
          IdTagged.mk(
            ~incomplete,
            [Util.Id.mk()],
            IdTagged.IdTag.empty_secondary,
            term,
          );
        };
        let drv_inc1 = mk_drv(~incomplete=[(Util.Id.mk(), drv_mask)]);
        let drv_inc2 = mk_drv(~incomplete=[(Util.Id.mk(), drv_mask)]);
        let drv_done = mk_drv(~incomplete=[]);
        check(
          bool,
          "Drv.Exp: annotation-blind eq misses completion",
          true,
          Drv.Exp.eq(~skip_hole=false, drv_inc1, drv_done),
        );
        check(
          bool,
          "Drv.Exp: eq_with_annotations detects completion",
          false,
          Drv.Exp.eq_with_annotations(~skip_hole=false, drv_inc1, drv_done),
        );
        check(
          bool,
          "Drv.Exp: unchanged incomplete term still compares equal",
          true,
          Drv.Exp.eq_with_annotations(~skip_hole=false, drv_inc1, drv_inc2),
        );
      },
    ),
    test_case(
      "Floats compare by bits, with every NaN alike",
      `Quick,
      () => {
        let eq = (x, y) =>
          Equality.semantic.exp(Exp.float(x), Exp.float(y));
        let syntactic_eq = (x, y) =>
          Equality.syntactic.exp(Exp.float(x), Exp.float(y));
        check(bool, "semantic: 0.0 is not -0.0", false, eq(0.0, -0.0));
        check(
          bool,
          "syntactic: 0.0 is not -0.0",
          false,
          syntactic_eq(0.0, -0.0),
        );
        check(bool, "semantic: nan is nan", true, eq(Float.nan, Float.nan));
        check(
          bool,
          "syntactic: nan is nan",
          true,
          syntactic_eq(Float.nan, Float.nan),
        );
        /* Native code keeps a NaN's payload; js_of_ocaml has one NaN. */
        let other_nan = Int64.float_of_bits(0x7FF0000000000001L);
        check(
          bool,
          "a NaN with another payload is a NaN",
          true,
          Float.is_nan(other_nan),
        );
        check(
          bool,
          "a NaN with another payload is nan",
          true,
          Util.FloatUtil.same(other_nan, Float.nan),
        );
      },
    ),
  ],
);
