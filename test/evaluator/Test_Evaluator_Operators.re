open Alcotest;
open Test_Evaluator_Prelude;
open Language.IdTagged.FreshGrammar;
open Exp;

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
    /* Bit operations. Int is unbounded two's complement. */
    test_case(
      "Int bitwise and, or, xor",
      `Quick,
      () => {
        parse_and_evaluate_test({|8|}, {|12 & 10|});
        parse_and_evaluate_test({|14|}, {|12 .|. 10|});
        parse_and_evaluate_test({|6|}, {|12 ~ 10|});
        parse_and_evaluate_test({|255|}, {|-1 & 255|});
        parse_and_evaluate_test({|true|}, {|(-8 .|. 3) == -5|});
      },
    ),
    test_case(
      "Int bitwise complement",
      `Quick,
      () => {
        evaluation_test("~5", int(-6), un_op(Int(BitNot), int(5)));
        parse_and_evaluate_test({|true|}, {|~5 == -6|});
        parse_and_evaluate_test({|true|}, {|~(-1) == 0|});
      },
    ),
    test_case(
      "Int shifts are exact",
      `Quick,
      () => {
        parse_and_evaluate_test({|48|}, {|3 << 4|});
        parse_and_evaluate_test({|true|}, {|(-48 >> 4) == -3|});
        parse_and_evaluate_test({|true|}, {|(-1 >> 100) == -1|});
        parse_and_evaluate_test({|true|}, {|1 << 100 == 2 ** 100|});
      },
    ),
    test_case(
      "Bit operations bind tighter than + and *",
      `Quick,
      () => {
        parse_and_evaluate_test({|9|}, {|1 + 2 << 2|});
        parse_and_evaluate_test({|9|}, {|1 .|. 2 * 3|});
        parse_and_evaluate_test({|true|}, {|(5 & 1 == 1) && (4 & 1 == 0)|});
      },
    ),
    test_case(
      "SInt bit operations, 64 bits",
      `Quick,
      () => {
        parse_and_evaluate_test({|true|}, {|use SInt in (12 & 10) == 8|});
        parse_and_evaluate_test({|true|}, {|use SInt in (12 .|. 10) == 14|});
        parse_and_evaluate_test({|true|}, {|use SInt in (12 ~ 10) == 6|});
        parse_and_evaluate_test({|true|}, {|use SInt in ~0 == -1|});
        parse_and_evaluate_test({|true|}, {|use SInt in (-16 >> 2) == -4|});
        /* counts are taken modulo 64 */
        parse_and_evaluate_test({|true|}, {|use SInt in (1 << 65) == 2|});
        parse_and_evaluate_test({|true|}, {|use SInt in (1 <<> 66) == 4|});
        parse_and_evaluate_test({|true|}, {|use SInt in (8 <>> 3) == 1|});
        parse_and_evaluate_test({|true|}, {|use SInt in (-1 <<> 17) == -1|});
      },
    ),
    test_case(
      "Nat bit operations",
      `Quick,
      () => {
        parse_and_evaluate_test({|true|}, {|use Nat in (12 ~ 10) == 6|});
        parse_and_evaluate_test({|true|}, {|use Nat in (1 << 3) == 8|});
        parse_and_evaluate_test({|true|}, {|use Nat in (12 >> 2) == 3|});
      },
    ),
    test_case("Bit operations stay Int under use Float", `Quick, () =>
      parse_and_evaluate_test({|2|}, {|use Float in 6 & 3|})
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
        parse_and_evaluate_test("x & y", "(x & y) : Int");
        parse_and_evaluate_test("x .|. y", "(x .|. y) : Int");
        parse_and_evaluate_test("x ~ y", "(x ~ y) : Int");
        parse_and_evaluate_test("x << y", "(x << y) : Int");
        parse_and_evaluate_test("x >> y", "(x >> y) : Int");
      },
    ),
  ],
);
