/**
 * This file contains tests to validate the `MakeTerm` module's ability to convert
 * zippers into expressions.
 */
open Alcotest;
module Fresh = Language.SyntaxTerm.Fresh;
/* A parse is written, as are the expected parses; parentheses and
   projectors aside */
let exp_typ =
  testable(
    Fmt.using(Language.SyntaxTerm.Exp.show, Fmt.string),
    Test_Menhir.equal_written,
  );

let parse_exp = (s: string) => {
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("Failed to parse expression: " ++ s)
  };
};
let exp_check = (expected, actual) =>
  check(exp_typ, actual, expected, parse_exp(actual));

let tests =
  Fresh.(
    "MakeTerm",
    Exp.[
      test_case("Integer Literal", `Quick, () => exp_check(int(0), "0")),
      test_case("Float literal", `Quick, () =>
        exp_check(float(2.000000), "2.000000")
      ),
      test_case("Empty Hole", `Quick, () => exp_check(empty_hole(), "?")),
      test_case("Free Variable", `Quick, () =>
        exp_check(var(Language.WrittenVar.of_literal("x")), "x")
      ),
      test_case("Parenthesized Expression", `Quick, () =>
        exp_check(parens(int(0)), "(0)")
      ),
      test_case("Floating operation", `Quick, () =>
        exp_check(bin_op(Float(Plus), float(1.0), float(2.0)), "1. +. 2.")
      ),
      test_case("Let Expression", `Quick, () =>
        exp_check(
          let_(
            Pat.var(Language.WrittenVar.of_literal("x")),
            int(1),
            var(Language.WrittenVar.of_literal("x")),
          ),
          "let x = 1 in x",
        )
      ),
      test_case("Function Application", `Quick, () =>
        exp_check(
          ap(
            Forward,
            var(Language.WrittenVar.of_literal("f")),
            var(Language.WrittenVar.of_literal("x")),
          ),
          "f(x)",
        )
      ),
      test_case("Named Function Definition", `Quick, () =>
        exp_check(
          let_(
            Pat.var(Language.WrittenVar.of_literal("f")),
            fun_(
              Pat.var(Language.WrittenVar.of_literal("x")),
              var(Language.WrittenVar.of_literal("x")),
              (),
              (),
            ), // It seems as though the function naming happens during elaboration and not during parsing
            int(1),
          ),
          "let f = fun x -> x in 1",
        )
      ),
      test_case("Incomplete Function Definition", `Quick, () =>
        exp_check(
          let_(
            Pat.empty_hole(),
            fun_(
              Pat.var(Language.WrittenVar.of_literal("x")),
              empty_hole(),
              (),
              (),
            ),
            empty_hole(),
          ),
          "let    = fun x ->   in  ",
        )
      ),
      test_case("Constructor", `Quick, () =>
        exp_check(
          constructor(Language.Constructor.of_literal("A"), ()),
          "A",
        )
      ),
      test_case("Type Alias", `Quick, () =>
        exp_check(
          ty_alias(
            TPat.var(Language.TypVar.of_literal("x")),
            Typ.int(),
            int(1),
          ),
          "type x = Int in 1",
        )
      ),
      test_case(
        "Duplicate constructors in type alias don't become bad entries",
        `Quick,
        ()
        // turning them into bad entries led to this regression
        // https://github.com/hazelgrove/hazel/issues/1458
        =>
          exp_check(
            ty_alias(
              TPat.var(Language.TypVar.of_literal("A2")),
              Typ.(
                sum([
                  Variant(
                    Language.Constructor.of_literal("A"),
                    Language.ConstructorMap.mk_variant_ann(
                      ~ids=[Util.Id.mk()],
                      (),
                    ),
                    None,
                  ),
                  Variant(
                    Language.Constructor.of_literal("A"),
                    Language.ConstructorMap.mk_variant_ann(
                      ~ids=[Util.Id.mk()],
                      (),
                    ),
                    None,
                  ),
                ])
              ),
              empty_hole(),
            ),
            "type A2 = A + A in ?",
          )
        ),
      test_case("Singleton Labeled Tuple ascription in let", `Quick, () =>
        exp_check(
          let_(
            Pat.asc(
              Pat.var(Language.WrittenVar.of_literal("x")),
              Typ.(
                parens(
                  prod_entries([
                    labeled(Language.LabelName.of_literal("l"), string()),
                  ]),
                )
              ),
            ),
            parens(string("a")),
            var(Language.WrittenVar.of_literal("x")),
          ),
          "let x : (l=String) = (\"a\") in x",
        )
      ),
      test_case("Assigning labeled tuple to variable", `Quick, () =>
        exp_check(
          let_(
            Pat.var(Language.WrittenVar.of_literal("x")),
            parens(
              tuple_entries([
                labeled(Language.LabelName.of_literal("l"), int(32)),
              ]),
            ),
            let_(
              Pat.(
                asc(
                  var(Language.WrittenVar.of_literal("y")),
                  Typ.(
                    parens(
                      prod_entries([
                        labeled(Language.LabelName.of_literal("l"), int()),
                      ]),
                    )
                  ),
                )
              ),
              var(Language.WrittenVar.of_literal("x")),
              var(Language.WrittenVar.of_literal("y")),
            ),
          ),
          "let x = (l=32) in
             let y : (l=Int) = x in y",
        )
      ),
      test_case("Multiple labels tuple", `Quick, () =>
        exp_check(
          parens(
            tuple_entries([
              labeled(Language.LabelName.of_literal("l"), int(32)),
              labeled(Language.LabelName.of_literal("l2"), string("")),
            ]),
          ),
          {|(l=32, l2="")|},
        )
      ),
      test_case("Multiple labels in let tuple", `Quick, () =>
        exp_check(
          let_(
            Pat.(
              asc(
                var(Language.WrittenVar.of_literal("x")),
                Typ.(
                  parens(
                    prod_entries([
                      labeled(Language.LabelName.of_literal("l"), int()),
                      labeled(Language.LabelName.of_literal("l2"), string()),
                    ]),
                  )
                ),
              )
            ),
            parens(
              tuple_entries([
                labeled(Language.LabelName.of_literal("l"), int(32)),
                labeled(Language.LabelName.of_literal("l2"), string("")),
              ]),
            ),
            var(Language.WrittenVar.of_literal("x")),
          ),
          {|let x : (l=Int, l2=String) = (l=32, l2="") in x|},
        )
      ),
      test_case("Unparenthesized labeled tuple element in list", `Quick, () => {
        exp_check(
          list_lit([
            tuple_entries([
              labeled(Language.LabelName.of_literal("l"), int(32)),
            ]),
            int(1),
          ]),
          {|[l=32, 1]|},
        )
      }),
      test_case("Malformed label in singleton tuple", `Quick, () =>
        exp_check(
          parens(tuple_entries([labeled'(Label.invalid("1"), int(3))])),
          "(1=3)",
        )
      ),
      test_case("Quoted label in tuple", `Quick, () =>
        exp_check(
          tuple_entries([
            labeled(Language.LabelName.of_literal("a"), int(3)),
          ]),
          "(`a`=3)",
        )
      ),
      test_case("Quoted label in projection", `Quick, () =>
        exp_check(
          dot(
            empty_hole(),
            Label.label(Language.LabelName.of_literal("a")),
          ),
          "?.`a`",
        )
      ),
      test_case(
        "Quoted label with non-alpha characters",
        `Quick,
        () => {
          exp_check(
            dot(
              empty_hole(),
              Label.label(Language.LabelName.of_literal("a-b_c")),
            ),
            "?.`a-b_c`",
          );
          exp_check(
            tuple_entries([
              labeled(Language.LabelName.of_literal(" "), int(1)),
              labeled(Language.LabelName.of_literal(""), int(2)),
            ]),
            "(` `=1, ``=2)",
          );
          exp_check(
            tuple_entries([
              labeled(
                Language.LabelName.of_literal("multi word label"),
                int(1),
              ),
            ]),
            "(`multi word label`=1)",
          );
        },
      ),
      test_case(
        "Tuple extension and function application precedence", `Quick, () =>
        exp_check(
          tuple_extension(
            tuple([]),
            ap(
              Forward,
              var(Language.WrittenVar.of_literal("from_lvs")),
              list_lit([]),
            ),
          ),
          {|() ... from_lvs([])|},
        )
      ),
      test_case("Quoted label in pattern", `Quick, () =>
        exp_check(
          fun_(
            Pat.(
              tuple_entries([
                labeled(Language.LabelName.of_literal("a"), empty_hole()),
              ])
            ),
            empty_hole(),
            (),
            (),
          ),
          {|fun (`a`=?) -> ?|},
        )
      ),
      test_case("Quoted label in type", `Quick, () =>
        exp_check(
          ty_alias(
            TPat.var(Language.TypVar.of_literal("t")),
            Typ.(
              prod_entries([
                labeled(Language.LabelName.of_literal("a"), Typ.int()),
              ])
            ),
            empty_hole(),
          ),
          {|type t = (`a`=Int) in ?|},
        )
      ),
      test_case("Dot projection with Quoted label", `Quick, () =>
        exp_check(
          dot(
            empty_hole(),
            Label.label(Language.LabelName.of_literal("a")),
          ),
          "? . `a`",
        )
      ),
      test_case("Scientific notation floating point", `Quick, () =>
        exp_check(float(1.2e30), "1.2e30")
      ),
      test_case("group_by_label flips variable to label sort", `Quick, () => {
        exp_check(
          ap(
            Forward,
            var(Language.WrittenVar.of_literal("group_by_label")),
            tuple([
              label_lit(Language.LabelName.of_literal("l")),
              list_lit([]),
            ]),
          ),
          {|group_by_label(`l`,  [])|},
        )
      }),
      test_case("Livelit name parsing", `Quick, () =>
        exp_check(
          livelit_name(Language.LivelitName.of_literal("slider")),
          "^slider",
        )
      ),
      test_case("Livelit ap parsing", `Quick, () =>
        exp_check(
          ap(
            Forward,
            livelit_name(Language.LivelitName.of_literal("slider")),
            int(50),
          ),
          "^slider(50)",
        )
      ),
      test_case("Product extension in ascription", `Quick, () =>
        exp_check(
          asc(
            empty_hole(),
            Typ.(
              prod_extension(
                prod_entries([
                  labeled(Language.LabelName.of_literal("a"), int()),
                  Unlabeled(string()),
                ]),
                prod_entries([
                  labeled(Language.LabelName.of_literal("b"), int()),
                  labeled(Language.LabelName.of_literal("c"), float()),
                ]),
              )
            ),
          ),
          "? : (a=Int, String) ... (b=Int, c=Float)",
        )
      ),
      test_case("Singleton unlabeled tuple", `Quick, () =>
        exp_check(
          tuple_entries([labeled'(Label.explicit_nonlabel(), int(1))]),
          "(_ = 1)",
        )
      ),
      test_case("Multiple unlabeled tuple entries", `Quick, () =>
        exp_check(
          tuple_entries([
            labeled'(Label.explicit_nonlabel(), int(1)),
            labeled'(Label.explicit_nonlabel(), int(2)),
            labeled'(Label.explicit_nonlabel(), int(3)),
          ]),
          "(_ = 1, _ = 2, _ = 3)",
        )
      ),
      test_case("Explicit unlabeled in type", `Quick, () =>
        exp_check(
          asc(
            empty_hole(),
            Typ.(prod_entries([labeled'(Label.explicit_nonlabel(), int())])),
          ),
          "? : (_=Int)",
        )
      ),
      test_case("Explicit unlabeled in pattern", `Quick, () =>
        exp_check(
          let_(
            Pat.(
              tuple_entries([
                labeled'(
                  Label.explicit_nonlabel(),
                  var(Language.WrittenVar.of_literal("x")),
                ),
              ])
            ),
            tuple_entries([labeled'(Label.explicit_nonlabel(), int(1))]),
            var(Language.WrittenVar.of_literal("x")),
          ),
          {|let (_=x) = (_=1) in x|},
        )
      ),
      /* Module parsing tests */
      test_case("Empty module", `Quick, () =>
        exp_check(module_([]), {|{}|})
      ),
      test_case("Module with single let binding", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_let(
              Pat.var(Language.WrittenVar.of_literal("x")),
              int(1),
            ),
          ]),
          {|{ let x = 1 }|},
        )
      ),
      test_case("Module with multiple bindings", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_let(
              Pat.var(Language.WrittenVar.of_literal("x")),
              int(1),
            ),
            Mod.mod_let(
              Pat.var(Language.WrittenVar.of_literal("y")),
              int(2),
            ),
          ]),
          {|{ let x = 1; let y = 2 }|},
        )
      ),
      test_case("Module with type alias", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_type(
              TPat.var(Language.TypVar.of_literal("T")),
              Typ.int(),
            ),
            Mod.mod_let(
              Pat.var(Language.WrittenVar.of_literal("x")),
              int(1),
            ),
          ]),
          {|{ type T = Int; let x = 1 }|},
        )
      ),
      test_case("Module dot access", `Quick, () =>
        exp_check(
          dot(
            module_([
              Mod.mod_let(
                Pat.var(Language.WrittenVar.of_literal("x")),
                int(1),
              ),
            ]),
            Label.label(Language.LabelName.of_literal("x")),
          ),
          {|{ let x = 1 }.x|},
        )
      ),
      test_case("Nested module", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_let(
              Pat.var(Language.WrittenVar.of_literal("m")),
              module_([
                Mod.mod_let(
                  Pat.var(Language.WrittenVar.of_literal("y")),
                  int(1),
                ),
              ]),
            ),
          ]),
          {|{ let m = { let y = 1 } }|},
        )
      ),
      /* Note: M.x parses as Dot(Constructor("M"), Label("x")) because
         MakeTerm produces Constructor for capitalized names in expression
         position. The capitalized-to-Var fallback happens during statics. */
      test_case("Module keyword", `Quick, () =>
        exp_check(
          module_exp(
            MPat.var(Language.Var.of_literal("M")),
            module_([
              Mod.mod_let(
                Pat.var(Language.WrittenVar.of_literal("x")),
                int(1),
              ),
            ]),
            dot(
              constructor(Language.Constructor.of_literal("M"), ()),
              Label.label(Language.LabelName.of_literal("x")),
            ),
          ),
          {|module M = { let x = 1 } in M.x|},
        )
      ),
      test_case("Module keyword lowercase", `Quick, () =>
        exp_check(
          module_exp(
            MPat.var(Language.Var.of_literal("m")),
            module_([
              Mod.mod_let(
                Pat.var(Language.WrittenVar.of_literal("x")),
                int(1),
              ),
            ]),
            dot(
              var(Language.WrittenVar.of_literal("m")),
              Label.label(Language.LabelName.of_literal("x")),
            ),
          ),
          {|module m = { let x = 1 } in m.x|},
        )
      ),
      test_case("Module with bare expression", `Quick, () =>
        exp_check(module_([Mod.mod_exp(int(42))]), {|{ 42 }|})
      ),
      /* Regression: parenthesizing a grout-rooted segment classifies the
       * paren tile at Sort.Any, which used to derive an op(Any, []) mold
       * (one child, empty in_) — List.nth raised in Segment.remold_tile
       * and MakeTerm's tile kids. */
      test_case(
        "Parenthesize grout-rooted segment",
        `Quick,
        () => {
          let seg = [Haz3lcore.Piece.mk_grout(Haz3lcore.Grout.Convex)];
          let wrapped = [Haz3lcore.Segment.parenthesize(seg)];
          let _ = Haz3lcore.Segment.remold(wrapped, Haz3lcore.Sort.Exp);
          let _ = Haz3lcore.MakeTerm.go(wrapped);
          ();
        },
      ),
    ],
  );
