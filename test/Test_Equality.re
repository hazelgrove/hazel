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

/* Two terms that differ in something printing keeps are different under
   `printed`, whichever comes first. */
let printing_keeps = (msg, equal: Equality.equality => bool) => {
  check(bool, msg ++ " under printed", false, equal(Equality.printed));
  check(
    bool,
    msg ++ " under printed, flipped",
    false,
    equal(flip(Equality.printed)),
  );
};

/* The pieces of a hole: the numbers, as expressions. */
let numbers = List.map(~f=n => Grammar.Exp(Exp.int(n)));

/* A property of `printed_form`: it is a normal form. Quick, as it is light and
   the one test that takes every form of term through it. */
let printed_form_test =
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name="A term equals its own printed form under printed",
      ~count=300,
      QCheck_Util.arb_exp_full(),
      e =>
      Equality.printed.any(Exp(e), Equality.printed_form(Exp(e)))
    ),
  );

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
      "Printed: a `_=` mark is lost alone in a tuple and nowhere else",
      `Quick,
      () => {
        let exp = Exp.tup_label(Exp.explicit_non_label());
        let pat = Pat.tup_label(Pat.explicit_non_label());
        let typ = Typ.tup_label(Typ.explicit_non_label());
        let one = () => Exp.int(1);
        let two = () => Exp.int(2);
        let x = () => Pat.var("x");
        let y = () => Pat.var("y");
        printing_loses("(_=1) ≈ the one-tuple of 1", eq =>
          eq.exp(Exp.tuple([exp(one())]), Exp.tuple([one()]))
        );
        printing_loses("pattern (_=x) ≈ the one-tuple of x", eq =>
          eq.pat(Pat.tuple([pat(x())]), Pat.tuple([x()]))
        );
        printing_loses("type (_=Int) ≈ the one-tuple of Int", eq =>
          eq.typ(Typ.prod([typ(Typ.int())]), Typ.prod([Typ.int()]))
        );
        printing_keeps("(_=1, 2) vs (1, 2)", eq =>
          eq.exp(Exp.tuple([exp(one()), two()]), Exp.tuple([one(), two()]))
        );
        printing_keeps("f(_=1, 2) vs f(1, 2)", eq => {
          let f = args => Exp.ap(Forward, Exp.var("f"), Exp.tuple(args));
          eq.exp(f([exp(one()), two()]), f([one(), two()]));
        });
        printing_keeps("(_=1) vs 1", eq =>
          eq.exp(Exp.tuple([exp(one())]), one())
        );
        printing_keeps("pattern (_=x, y) vs (x, y)", eq =>
          eq.pat(Pat.tuple([pat(x()), y()]), Pat.tuple([x(), y()]))
        );
        printing_keeps("type (_=Int, Bool) vs (Int, Bool)", eq =>
          eq.typ(
            Typ.prod([typ(Typ.int()), Typ.bool()]),
            Typ.prod([Typ.int(), Typ.bool()]),
          )
        );
      },
    ),
    test_case(
      "Printed: a labeled field of a larger tuple is not a one-tuple in it",
      `Quick,
      () => {
        let field = () => Exp.tup_label(Exp.label("a"), Exp.int(1));
        let pat_field = () => Pat.tup_label(Pat.label("a"), Pat.var("x"));
        let typ_field = () => Typ.tup_label(Typ.label("a"), Typ.int());
        printing_keeps("((a=1), 2) vs (a=1, 2)", eq =>
          eq.exp(
            Exp.tuple([Exp.tuple([field()]), Exp.int(2)]),
            Exp.tuple([field(), Exp.int(2)]),
          )
        );
        printing_keeps("((a=1), 2), parenthesized field, vs (a=1, 2)", eq =>
          eq.exp(
            Exp.tuple([Exp.parens(field()), Exp.int(2)]),
            Exp.tuple([field(), Exp.int(2)]),
          )
        );
        printing_keeps("f((a=1), _) vs f(a=1, _)", eq => {
          let f = arg =>
            Exp.deferred_ap(Exp.var("f"), [arg, Exp.deferral(InAp)]);
          eq.exp(f(Exp.tuple([field()])), f(field()));
        });
        printing_keeps("pattern ((a=x), y) vs (a=x, y)", eq =>
          eq.pat(
            Pat.tuple([Pat.tuple([pat_field()]), Pat.var("y")]),
            Pat.tuple([pat_field(), Pat.var("y")]),
          )
        );
        printing_keeps("type ((a=Int), Bool) vs (a=Int, Bool)", eq =>
          eq.typ(
            Typ.prod([Typ.prod([typ_field()]), Typ.bool()]),
            Typ.prod([typ_field(), Typ.bool()]),
          )
        );
        /* A list's elements are no tuple's, nor is a field of a field. */
        printing_loses("[a=1, 2] ≈ [(a=1), 2]", eq =>
          eq.exp(
            Exp.list_lit([field(), Exp.int(2)]),
            Exp.list_lit([Exp.tuple([field()]), Exp.int(2)]),
          )
        );
        printing_loses("(b=a=1, 2) ≈ (b=(a=1), 2)", eq => {
          let t = e =>
            Exp.tuple([Exp.tup_label(Exp.label("b"), e), Exp.int(2)]);
          eq.exp(t(field()), t(Exp.tuple([field()])));
        });
      },
    ),
    test_case(
      "Printed: a hole keeps its contents",
      `Quick,
      () => {
        let holes = (msg, differ) => {
          differ(msg ++ " 1x vs 2y", `Invalid("1x"), `Invalid("2y"));
          differ(msg ++ " 1x vs a hole", `Invalid("1x"), `Empty);
          differ(msg ++ " 1 2 vs 3 4", `Multi([1, 2]), `Multi([3, 4]));
          differ(msg ++ " 1 2 vs 1 2 3", `Multi([1, 2]), `Multi([1, 2, 3]));
          differ(msg ++ " 1 2 vs a hole", `Multi([1, 2]), `Empty);
        };
        let exp =
          fun
          | `Invalid(s) => Exp.invalid(s)
          | `Empty => Exp.empty_hole()
          | `Multi(ns) => Exp.multi_hole(numbers(ns));
        let pat =
          fun
          | `Invalid(s) => Pat.invalid(s)
          | `Empty => Pat.empty_hole()
          | `Multi(ns) => Pat.multi_hole(numbers(ns));
        let typ =
          fun
          | `Invalid(s) => Typ.unknown(Hole(Invalid(s)))
          | `Empty => Typ.unknown(Hole(EmptyHole))
          | `Multi(ns) => Typ.unknown(Hole(MultiHole(numbers(ns))));
        let tpat =
          fun
          | `Invalid(s) => TPat.invalid(s)
          | `Empty => TPat.empty_hole()
          | `Multi(ns) => TPat.multi_hole(numbers(ns));
        holes("expression", (msg, a, b) =>
          printing_keeps(msg, eq => eq.exp(exp(a), exp(b)))
        );
        holes("pattern", (msg, a, b) =>
          printing_keeps(msg, eq => eq.pat(pat(a), pat(b)))
        );
        holes("type", (msg, a, b) =>
          printing_keeps(msg, eq => eq.typ(typ(a), typ(b)))
        );
        holes("type pattern", (msg, a, b) =>
          printing_keeps(msg, eq => eq.tpat(tpat(a), tpat(b)))
        );
        printing_loses("what printing loses inside a hole", eq =>
          eq.exp(
            Exp.multi_hole([Exp(Exp.parens(Exp.int(1)))]),
            Exp.multi_hole([Exp(Exp.int(1))]),
          )
        );
      },
    ),
    test_case(
      "Printed: a hole keeps the operator between its pieces",
      `Quick,
      () => {
        let read = text =>
          switch (Haz3lcore.Parser.to_term(text, ~root=Exp)) {
          | Some(e) => e
          | None => Alcotest.fail("parse failed: " ++ text)
          };
        printing_keeps("1 !!! 2 vs 1 %% 2", eq =>
          eq.exp(read("1 !!! 2"), read("1 %% 2"))
        );
        check(
          bool,
          "1 !!! 2 is itself",
          true,
          Equality.printed.exp(read("1 !!! 2"), read("1 !!! 2")),
        );
        /* A keyword, or the start of one, joins pieces as an operator does. */
        let joined = [
          "1 2",
          "1 !!! 2",
          "1 e 2",
          "1 th 2",
          "1 el 2",
          "1 in 2",
          "1 then 2",
          "1 end 2",
        ];
        List.iteri(joined, ~f=(i, a) =>
          List.iteri(joined, ~f=(j, b) =>
            check(
              bool,
              a ++ " vs " ++ b,
              Int.equal(i, j),
              Equality.printed.exp(read(a), read(b)),
            )
          )
        );
        printing_keeps("pattern x th y vs x el y", eq =>
          eq.exp(read("let x th y = 1 in 2"), read("let x el y = 1 in 2"))
        );
        printing_keeps("type Int th Int vs Int el Int", eq =>
          eq.exp(
            read("let x : Int th Int = 1 in 2"),
            read("let x : Int el Int = 1 in 2"),
          )
        );
      },
    ),
    test_case(
      "Printed: the kinds of unknown type that print as ? are equal",
      `Quick,
      () => {
        let equal = (msg, a, b) =>
          printing_loses(msg, eq => eq.typ(Typ.unknown(a), Typ.unknown(b)));
        equal("internal ≈ ?", Internal, Hole(EmptyHole));
        equal("switch ≈ ?", SynSwitch, Hole(EmptyHole));
        equal("internal ≈ switch", Internal, SynSwitch);
      },
    ),
    test_case(
      "Printed: a sum type keeps its constructors' order and repeats",
      `Quick,
      () => {
        let variant = (~of_=?, c) =>
          ConstructorMap.Variant(c, ConstructorMap.empty_variant_ann, of_);
        let differ = (msg, a, b) =>
          printing_keeps(msg, eq => eq.typ(Typ.sum(a), Typ.sum(b)));
        let a_int = () => variant("A", ~of_=Typ.int());
        let a_bool = () => variant("A", ~of_=Typ.bool());
        differ(
          "A + B vs B + A",
          [variant("A"), variant("B")],
          [variant("B"), variant("A")],
        );
        differ(
          "A + A vs + A",
          [variant("A"), variant("A")],
          [variant("A")],
        );
        differ(
          "A(Int) + A(Bool) vs + A(Int)",
          [a_int(), a_bool()],
          [a_int()],
        );
        differ(
          "A(Int) + A(Bool) vs A(Int) + A(Int)",
          [a_int(), a_bool()],
          [a_int(), a_int()],
        );
        differ(
          "bad entries Int + Bool vs Bool + Int",
          [BadEntry(Typ.int()), BadEntry(Typ.bool())],
          [BadEntry(Typ.bool()), BadEntry(Typ.int())],
        );
        printing_keeps("the same inside an expression and a pattern", eq => {
          let e = (a, b) =>
            Exp.let_(
              Pat.asc(Pat.var("x"), Typ.sum([variant(a), variant(b)])),
              Exp.int(1),
              Exp.var("x"),
            );
          eq.exp(e("A", "B"), e("B", "A"));
        });
        check(
          bool,
          "A(Int) + A(Bool) is itself",
          true,
          Equality.printed.typ(
            Typ.sum([a_int(), a_bool()]),
            Typ.sum([a_int(), a_bool()]),
          ),
        );
      },
    ),
    test_case(
      "Printed: a function's argument type is its pattern's ascription",
      `Quick,
      () => {
        let typed = () =>
          Exp.fn(Pat.var("x"), Exp.var("x"), Some(Typ.int()), Some("f"));
        printing_loses("a typed function ≈ fun x : Int -> x", eq =>
          eq.exp(
            typed(),
            Exp.fn(
              Pat.asc(Pat.var("x"), Typ.int()),
              Exp.var("x"),
              None,
              None,
            ),
          )
        );
        printing_keeps("a typed function vs fun x -> x", eq =>
          eq.exp(typed(), Exp.fn(Pat.var("x"), Exp.var("x"), None, None))
        );
      },
    ),
    test_case(
      "Printed: what a print never shows is lost",
      `Quick,
      () => {
        let fold: Grammar.projector_data = {
          kind: Fold,
          model: "",
        };
        let one = () => Exp.int(1);
        let wrapped = (msg, term) =>
          printing_loses(msg, eq => eq.exp(Language.Exp.fresh(term), one()));
        wrapped("a projector", Projector(fold, one()));
        wrapped("a dynamic error", DynamicErrorHole(one(), DivideByZero));
        wrapped("a closure", Closure(Environment.empty, one()));
        wrapped("a residue", Filter(Residue(0, (Step, One)), one()));
        printing_loses("a projector on a pattern", eq =>
          eq.pat(
            Language.Pat.fresh(Projector(fold, Pat.var("x"))),
            Pat.var("x"),
          )
        );
        printing_loses("a projector on a type", eq =>
          eq.typ(Language.Typ.fresh(Projector(fold, Typ.int())), Typ.int())
        );
        printing_loses("a constructor's type", eq =>
          eq.exp(
            Exp.constructor("A", Some(Some(Typ.int()))),
            Exp.constructor("A", None),
          )
        );
        printing_loses("a constructor pattern's type", eq =>
          eq.pat(
            Pat.constructor("A", Some(Some(Typ.int()))),
            Pat.constructor("A", None),
          )
        );
        let typfun = (tp, name) =>
          Language.Exp.fresh(TypFun(TPat.var(tp), one(), name));
        /* `syntactic` overlooks these two as well. */
        let lost = (msg, a, b) =>
          check(bool, msg, true, Equality.printed.exp(a, b));
        lost(
          "a type function's name",
          typfun("a", Some("f")),
          typfun("a", None),
        );
        printing_keeps("a type function's parameter", eq =>
          eq.exp(typfun("a", None), typfun("b", None))
        );
        let fix = (x, env) =>
          Language.Exp.fresh(FixF(Pat.var(x), one(), env));
        lost(
          "a fixpoint's environment",
          fix("x", Some(Environment.empty)),
          fix("x", None),
        );
        printing_keeps("a fixpoint's pattern", eq =>
          eq.exp(fix("x", None), fix("y", None))
        );
        /* A filter the user wrote is part of the program. */
        printing_keeps("a written filter vs its body", eq =>
          eq.exp(
            Language.Exp.fresh(
              Filter(
                Filter({
                  pat: one(),
                  act: (Step, One),
                }),
                one(),
              ),
            ),
            one(),
          )
        );
      },
    ),
    test_case(
      "Printed: rules, items and module names lose the same things",
      `Quick,
      () => {
        let in_parens = n => Exp.parens(Exp.int(n));
        let rule = e =>
          IdTagged.fresh(Grammar.Rules(Exp.var("x"), [(Pat.wild(), e)]));
        printing_loses("a rule's parentheses", eq =>
          eq.rul(rule(in_parens(1)), rule(Exp.int(1)))
        );
        printing_keeps("a rule's body", eq =>
          eq.rul(rule(Exp.int(1)), rule(Exp.int(2)))
        );
        let item = e => Mod.mod_let(Pat.var("x"), e);
        printing_loses("a module item's parentheses", eq =>
          eq.mod_(item(in_parens(1)), item(Exp.int(1)))
        );
        printing_keeps("a module item's definition", eq =>
          eq.mod_(item(Exp.int(1)), item(Exp.int(2)))
        );
        let sig_item = t =>
          Language.Sig.fresh(SigLet(Pat.asc(Pat.var("x"), t)));
        printing_loses("a signature item's parentheses", eq =>
          eq.sig_(sig_item(Typ.parens(Typ.int())), sig_item(Typ.int()))
        );
        printing_keeps("a signature item's type", eq =>
          eq.sig_(sig_item(Typ.int()), sig_item(Typ.bool()))
        );
        let name = t =>
          Language.MPat.fresh(Asc(Language.MPat.fresh(Var("M")), t));
        printing_loses("parentheses in a module name's type", eq =>
          eq.mpat(name(Typ.parens(Typ.int())), name(Typ.int()))
        );
        printing_keeps("a module name's type", eq =>
          eq.mpat(name(Typ.int()), name(Typ.bool()))
        );
      },
    ),
    printed_form_test,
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
        printing_loses("{ let (_=x) } ≈ { let <the one-tuple of x> }", eq =>
          eq.exp(
            mod_with(
              Pat.tuple([
                Pat.tup_label(
                  Language.Pat.fresh(ExplicitNonlabel),
                  Pat.var("x"),
                ),
              ]),
            ),
            mod_with(Pat.tuple([Pat.var("x")])),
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
