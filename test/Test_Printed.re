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
   `Printed.equal`, whichever comes first, and not under `syntactic`. */
let printing_loses = (msg, equal: Equality.equality => bool) => {
  check(bool, msg ++ " under Printed.equal", true, equal(Printed.equal));
  check(
    bool,
    msg ++ " under Printed.equal, flipped",
    true,
    equal(flip(Printed.equal)),
  );
  check(bool, msg ++ " under syntactic", false, equal(Equality.syntactic));
};

/* Two terms that differ in something printing keeps are different under
   `Printed.equal`, whichever comes first. */
let printing_keeps = (msg, equal: Equality.equality => bool) => {
  check(bool, msg ++ " under Printed.equal", false, equal(Printed.equal));
  check(
    bool,
    msg ++ " under Printed.equal, flipped",
    false,
    equal(flip(Printed.equal)),
  );
};

/* The pieces of a hole: the numbers, as expressions. */
let numbers = List.map(~f=n => Grammar.Exp(Exp.int(n)));

/* The laws of the normal form: a term has the same form as with its type
   variables named apart, and as its own form; and two terms of one form still
   have one form when it is taken again. */
let is_normal_form = (any: Any.t): bool => {
  let apart = Any.written_apart(any);
  let equal = Printed.equal.any;
  equal(any, apart)
  && equal(any, Printed.form(any))
  && equal(Printed.form(any), Printed.form(apart));
};

/* [e] with each type variable, at a binder or a use, one of
   Test_Typ.shadowing_pool, which has renamings that clash. Terms are
   generated with written names only. */
let with_shadowing = (e: Language.Exp.t, seed: int): Language.Exp.t => {
  let rand = Stdlib.Random.State.make([|seed|]);
  let draw = () =>
    QCheck.Gen.generate1(
      ~rand,
      QCheck.Gen.oneof_list(Test_Typ.shadowing_pool),
    );
  Language.Exp.map_term(
    ~f_typ=
      (continue, t) =>
        Option.is_some(Language.Typ.var_of(t))
          ? {
            ...t,
            term: Var(draw()),
          }
          : continue(t),
    ~f_tpat=
      (continue, tp) =>
        Option.is_some(Language.TPat.tyvar_of_utpat(tp))
          ? Language.TPat.rename(draw(), tp) : continue(tp),
    e,
  );
};

/* Quick, as they are light, and the first is the one test that takes every
   form of term through `form`. */
let normal_form_tests = [
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name="the form of a term is a normal form",
      ~count=300,
      QCheck.pair(QCheck_Util.arb_exp_full(), QCheck.int),
      ((e, seed)) =>
      is_normal_form(Exp(e))
      && is_normal_form(Exp(with_shadowing(e, seed)))
    ),
  ),
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name="the form of a type with shadowing is a normal form",
      ~count=1000,
      QCheck.make(~print=Language.Typ.show, Test_Typ.gen_shadowing),
      ty =>
      is_normal_form(Typ(ty))
    ),
  ),
];

let read = (text: string): Language.Exp.t =>
  switch (Haz3lcore.Parser.to_term(text, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("parse failed: " ++ text)
  };

/* Renamed type variables print by names that tell them apart, so a term with
   them equals its print read back. */
let print_reads_back_test =
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(
      ~name="a type with shadowing equals its print read back",
      ~count=300,
      QCheck.make(~print=Language.Typ.show, Test_Typ.gen_shadowing),
      ty => {
        let e = Exp.asc(Exp.int(1), Language.Typ.replace_temp(ty));
        Printed.equal.exp(e, read(QCheck_Util.show_core_exp(e)));
      },
    ),
  );

/* A module whose single item is `let <p> = 1`. */
let mod_with = p => Exp.module_([Mod.mod_let(p, Exp.int(1))]);

let tests = (
  "Printed",
  [
    test_case(
      "Nat, SInt and Int literals and operators are equal",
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
    test_case("a builtin equals the variable of its name", `Quick, () =>
      printing_loses("BuiltinFun(sin) ≈ sin", eq =>
        eq.exp(Exp.builtin_fun("sin"), Exp.var("sin"))
      )
    ),
    test_case(
      "an explicit nonlabel equals an underscore",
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
      "a bare labeled field equals its one-tuple",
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
      "a `_=` mark is lost alone in a tuple and nowhere else",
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
      "a labeled field of a larger tuple is not a one-tuple in it",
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
      "a hole keeps its contents",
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
      "a hole keeps the operator between its pieces",
      `Quick,
      () => {
        printing_keeps("1 !!! 2 vs 1 %% 2", eq =>
          eq.exp(read("1 !!! 2"), read("1 %% 2"))
        );
        check(
          bool,
          "1 !!! 2 is itself",
          true,
          Printed.equal.exp(read("1 !!! 2"), read("1 !!! 2")),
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
              Printed.equal.exp(read(a), read(b)),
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
      "the kinds of unknown type that print as ? are equal",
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
      "a sum type keeps its constructors' order and repeats",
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
          Printed.equal.typ(
            Typ.sum([a_int(), a_bool()]),
            Typ.sum([a_int(), a_bool()]),
          ),
        );
      },
    ),
    test_case(
      "a function's argument type is its pattern's ascription",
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
      "what a print never shows is lost",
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
          check(bool, msg, true, Printed.equal.exp(a, b));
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
      "rules, items and module names lose the same things",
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
    test_case("a sum's bad entry of a name equals the variant", `Quick, () =>
      printing_loses("+ a as a bad entry ≈ + a as a variant", eq =>
        eq.typ(
          Typ.sum([BadEntry(Typ.var("a"))]),
          Typ.sum([Variant("a", ConstructorMap.empty_variant_ann, None)]),
        )
      )
    ),
    test_case(
      "a sum's bad entry that is not a name stays a bad entry",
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
              Printed.equal.typ(bad(t), variant),
            );
            check(
              bool,
              msg ++ " is itself",
              true,
              Printed.equal.typ(bad(t), bad(t)),
            );
          },
        );
        printing_loses("+ (a) as a bad entry ≈ + a as a variant", eq =>
          eq.typ(bad(Typ.parens(a())), variant)
        );
      },
    ),
    test_case(
      "an internal unknown type in a module type item is a hole",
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
      "the lost distinctions stay distinct otherwise",
      `Quick,
      () => {
        let differ = (msg, e1, e2) =>
          check(bool, msg, false, Printed.equal.exp(e1, e2));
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
          "Float(1e-9) vs Float(2e-9)",
          Exp.float(1e-9),
          Exp.float(2e-9),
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
          Printed.equal.typ(
            Typ.sum([BadEntry(Typ.var("a"))]),
            Typ.sum([BadEntry(Typ.var("b"))]),
          ),
        );
      },
    ),
    test_case("a float equals its print read back", `Quick, () =>
      List.iter(
        ~f=
          x => {
            let e = Exp.float(x);
            let text = QCheck_Util.show_core_exp(e);
            check(bool, text, true, Printed.equal.exp(e, read(text)));
          },
        /* the least and the greatest float, and some that need many digits */
        [5e-324, 1.72128496811e-05, 1. /. 3., 1e20, 1.7976931348623157e308],
      )
    ),
    test_case(
      "a builtin under a binder of its name equals the variable",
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
      "a module's let binder loses the same things as a pattern",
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
    test_case(
      "a renamed type variable equals the name it prints as",
      `Quick,
      () => {
        let a = Language.TyVar.of_written("a");
        let a' = TyVar_Util.renamed("a", 1);
        let var = x => Language.Typ.fresh(Var(x));
        let poly = (x, body) =>
          Language.Typ.fresh(Poly(Language.TPat.fresh(Var(x)), body));
        let typed = ty => Exp.asc(Exp.int(1), ty);
        let reads_as = (e, text) => {
          printing_loses(text, eq => eq.exp(e, read(text)));
          printing_loses(text ++ ", its own print", eq =>
            eq.exp(e, read(QCheck_Util.show_core_exp(e)))
          );
        };
        reads_as(typed(var(a')), "1 : a");
        reads_as(typed(poly(a', var(a'))), "1 : poly a -> a");
        let captures = () =>
          typed(poly(a, poly(a', Typ.arrow(var(a), var(a')))));
        reads_as(captures(), "1 : poly a -> poly a1 -> a -> a1");
        printing_keeps("a renaming that would capture", eq =>
          eq.exp(captures(), read("1 : poly a -> poly a -> a -> a"))
        );
        /* A sum's entry reads as a constructor of the name it prints as. */
        let entry = Typ.sum([BadEntry(var(a'))]);
        reads_as(
          typed(poly(a, poly(a', Typ.arrow(var(a), entry)))),
          "1 : poly a -> poly a1 -> a -> (+ a1)",
        );
      },
    ),
    print_reads_back_test,
    ...normal_form_tests,
  ],
);
