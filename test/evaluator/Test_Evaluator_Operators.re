open Alcotest;
open Test_Evaluator_Prelude;
open Language.IdTagged.FreshGrammar;
open Exp;

/* A literal and a negation take the kind their type asks for, when the program
   is written, and keep it. */
module NumberKinds = {
  let runs = (name, expected, program) =>
    test_case(name, `Quick, () =>
      check(dhexp_typ, program, expected, parse_and_evaluate(program))
    );

  /* An error stays one: 1 is an Int, and is not made a Float by the cast it
     meets when a step has put it there. */
  let stepped_literal =
    test_case(
      "A literal that a step puts under a cast keeps its kind",
      `Quick,
      () => {
        let next =
          switch (
            single_step(elaborate(parse_exp("let x = 1 in (x : Float)")))
          ) {
          | Some(next) => next
          | None => fail("expected a step")
          };
        let (info_map, again) =
          Language.(
            Statics.mk(CoreSettings.on, Builtins.ctx_init(None), next)
          );
        check(dhexp_typ, "elaborated again", next, again);
        check(
          Alcotest.int,
          "static errors",
          1,
          List.length(Language.Statics.Map.error_ids(info_map)),
        );
      },
    );

  let tests = [
    stepped_literal,
    runs(
      "A literal where an alias of Float is expected is a float",
      float(5.),
      "type F = Float in let x : F = 5 in x",
    ),
    runs(
      "A literal pattern where an alias of Float is expected is a float",
      Exp.int(1),
      "type F = Float in let x : F = 5 in case x | 5 => 1 | _ => 2 end",
    ),
    runs(
      "A negation where an alias of Float is expected is float negation",
      float(-5.),
      "type F = Float in let x : F = - 5 in x",
    ),
    runs(
      "Negating a variable of an alias of Float is float negation",
      float(-1.5),
      "type F = Float in let x : F = 1.5 in - x",
    ),
    runs(
      "Negating an ascription to an alias of an alias is float negation",
      float(-1.5),
      "type F = Float in type G = F in - (1.5 : G)",
    ),
    runs(
      "A literal where a recursive Float is expected is a float",
      float(5.),
      "let x : (rec T -> Float) = 5 in x",
    ),
    runs(
      "A literal pattern where a recursive Float is expected is a float",
      Exp.int(1),
      "let x : (rec T -> Float) = 5.0 in case x | 5 => 1 | _ => 2 end",
    ),
    runs(
      "A negation where a recursive Float is expected is float negation",
      float(-5.),
      "let x : (rec T -> Float) = - 5 in x",
    ),
    runs(
      "Negating a variable of a recursive Float is float negation",
      float(-1.5),
      "let x : (rec T -> Float) = 1.5 in - x",
    ),
    runs(
      "A negation in a branch of a negated Float is float negation",
      float(5.),
      "use Nat in - (if false then 1.5 else - 5)",
    ),
    runs(
      "A literal in a fixpoint in a branch of a negated Float is a float",
      float(-5.),
      "- (if false then 1.5 else (fix x -> 5))",
    ),
    test_case("Negating a float literal is float negation", `Quick, () =>
      check(dhexp_typ, "-1.5", Exp.float(-1.5), parse_and_evaluate("-1.5"))
    ),
    test_case("A float-annotated negation is float negation", `Quick, () =>
      check(
        dhexp_typ,
        "-5.",
        Exp.float(-5.),
        parse_and_evaluate("let x : Float = -5 in x"),
      )
    ),
  ];
};

let tests = (
  "Evaluator.Operators",
  [
    test_case("Integer sum", `Quick, () =>
      evaluation_test("4 + 5", int(9), bin_op(Int(Plus), int(4), int(5)))
    ),
    test_case("Negative integer literal", `Quick, () =>
      evaluation_test("-8", int(-8), un_op(Int(Minus), int(8)))
    ),
    /* Negation re-kinds by operand/analysis class (replace_un_op_cls):
       `-` on a float is float negation, not an Int type error. */
    test_case("Negative float literal, syn position", `Quick, () =>
      parse_and_evaluate_test({|true|}, {|-1.5 ==. 0. -. 1.5|})
    ),
    test_case("Negation of float variable", `Quick, () =>
      parse_and_evaluate_test({|true|}, {|let x = 2.5 in -x ==. 0. -. 2.5|})
    ),
    test_case("Float analysis retypes negated int literal", `Quick, () =>
      parse_and_evaluate_test(
        {|true|},
        {|let x: Float = -5 in x ==. 0. -. 5.|},
      )
    ),
    test_case("Negative int still Int under negation", `Quick, () =>
      parse_and_evaluate_test({|0|}, {|-5 + 5|})
    ),
    test_case("Negation of parenthesized float expression", `Quick, () =>
      parse_and_evaluate_test({|true|}, {|atan(0. -. 1.) ==. -(atan(1.))|})
    ),
    /* Under a `use` mode, a definitively-Int operand re-kinds negation
       back to Int (was a float op stuck on the Int operand). The `let`
       keeps the use-expression in synthetic position so the operand
       peek, not the ana branch, decides. */
    test_case("Int-ascribed operand negates under use Float", `Quick, () =>
      parse_and_evaluate_test(
        {|0|},
        {|let n = (use Float in -3 : Int) in n + 3|},
      )
    ),
    test_case("Bare literal under use Float still floats", `Quick, () =>
      parse_and_evaluate_test(
        {|true|},
        {|let y = (use Float in -3) in y ==. 0. -. 3.|},
      )
    ),
    /* Negative literal PATTERNS: MakeTerm folds prefix minus into the
       literal atom (patterns have no unary ops). */
    test_case("Negative int pattern matches", `Quick, () =>
      parse_and_evaluate_test(
        {|true|},
        {|case -5 | -5 => true | _ => false end|},
      )
    ),
    test_case("Negative float pattern matches", `Quick, () =>
      parse_and_evaluate_test({|1|}, {|case -2.5 | -2.5 => 1 | _ => 0 end|})
    ),
    test_case("Negative pattern rejects positive value", `Quick, () =>
      parse_and_evaluate_test({|0|}, {|case 5 | -5 => 1 | _ => 0 end|})
    ),
    test_case("Negative float patterns select correct arm", `Quick, () =>
      parse_and_evaluate_test(
        {|2|},
        {|case -1.5 | -2.5 => 1 | -1.5 => 2 | _ => 0 end|},
      )
    ),
    test_case("Inconsistent type ascription in subterm", `Quick, () =>
      parse_and_evaluate_test(
        "1 + ((4 : String) : Int)",
        {|1 + (4 : String)|},
      )
    ),
    test_case(
      "Ascriptions around indet operators collapse",
      `Quick,
      () => {
        parse_and_evaluate_test("x + y", "(x + y) : Int");
        parse_and_evaluate_test("x - y", "(x - y) : Int");
        parse_and_evaluate_test("x * y", "(x * y) : Int");
        parse_and_evaluate_test("x ** y", "(x ** y) : Int");
        parse_and_evaluate_test("x / y", "(x / y) : Int");
        parse_and_evaluate_test("x < y", "(x < y) : Bool");
        parse_and_evaluate_test("x <= y", "(x <= y) : Bool");
        parse_and_evaluate_test("x > y", "(x > y) : Bool");
        parse_and_evaluate_test("x >= y", "(x >= y) : Bool");
        parse_and_evaluate_test(
          ~ignore_dynamic_errors=true,
          "x == y",
          "(x == y) : Bool",
        );
        parse_and_evaluate_test(
          ~ignore_dynamic_errors=true,
          "x != y",
          "(x != y) : Bool",
        );
        parse_and_evaluate_test("s1 ++ s2", "(s1 ++ s2) : String");
        parse_and_evaluate_test("s1 +. s2", "(s1 +. s2) : Float");
        parse_and_evaluate_test("s1 -. s2", "(s1 -. s2) : Float");
        parse_and_evaluate_test("s1 *. s2", "(s1 *. s2) : Float");
        parse_and_evaluate_test("s1 **. s2", "(s1 **. s2) : Float");
        parse_and_evaluate_test("s1 /. s2", "(s1 /. s2) : Float");
        parse_and_evaluate_test("b1 && b2", "(b1 && b2) : Bool");
        parse_and_evaluate_test("b1 || b2", "(b1 || b2) : Bool");
      },
    ),
  ]
  @ NumberKinds.tests,
);
