open Alcotest;
open Test_Evaluator_Prelude;
open Language;
open IdTagged.FreshGrammar;
open Exp;
let tests = (
  "Evaluator.Poly_Equal",
  [
    test_case(
      "A nested unknown label precludes inequality in either field order",
      `Quick,
      () =>
      List.iter(
        [
          "Some((a=0, b=(?=2))) == Some((a=1, b=(?=2)))",
          "Some((b=(?=2), a=0)) == Some((b=(?=2), a=1))",
        ],
        ~f=expr =>
        parse_and_evaluate_test(
          ~ignore_constructor_types=true,
          expr,
          "type T = + Some(?) in " ++ expr,
        )
      )
    ),
    test_case("Unknown tuple labels keep equality indeterminate", `Quick, () =>
      parse_and_evaluate_test("(?=1) == (?=1)", "(?=1) == (?=1)")
    ),
    /* filling the ? labels apart would make the tuples incomparable */
    test_case(
      "An unknown label keeps equality indeterminate wherever it is",
      `Quick,
      () => {
        parse_and_evaluate_test(
          "(a=1, ?=2) == (a=3, ?=2)",
          "(a=1, ?=2) == (a=3, ?=2)",
        );
        parse_and_evaluate_test(
          "(?=2, a=1) == (?=2, a=3)",
          "(?=2, a=1) == (?=2, a=3)",
        );
      },
    ),
    test_case(
      "An unknown label inside a constructor keeps equality indeterminate",
      `Quick,
      () => {
        parse_and_evaluate_test(
          ~ignore_constructor_types=true,
          "Some((a=1, ?=2) : (a=Int, b=Int)) == Some((a=3, ?=2) : (a=Int, b=Int))",
          "type T = + Some((a=Int, b=Int)) in Some((a=1, ?=2)) == Some((a=3, ?=2))",
        );
        parse_and_evaluate_test(
          ~ignore_constructor_types=true,
          "Some((?=2, a=1) : (b=Int, a=Int)) == Some((?=2, a=3) : (b=Int, a=Int))",
          "type T = + Some((b=Int, a=Int)) in Some((?=2, a=1)) == Some((?=2, a=3))",
        );
      },
    ),
    test_case(
      "Labels that differ inside a constructor keep equality indeterminate",
      `Quick,
      () =>
      parse_and_evaluate_test(
        ~ignore_constructor_types=true,
        "Some(a=1, b=2) == Some(a=3, c=2)",
        "type T = + Some(?) in Some((a=1, b=2)) == Some((a=3, c=2))",
      )
    ),
    test_case(
      "Basic Polymorphic",
      `Quick,
      () => {
        evaluation_test(
          "Equal Integer",
          bool(false),
          elaborate(parse_exp("1 == 2")),
        );
        evaluation_test(
          "Equal Float",
          bool(true),
          elaborate(parse_exp("1. == 1.")),
        );
        evaluation_test(
          "Equal Bool",
          bool(false),
          elaborate(parse_exp("false != false")),
        );
        evaluation_test(
          "Equal String",
          bool(true),
          elaborate(parse_exp("\"str\" == \"str\"")),
        );
        evaluation_test(
          "Equal List 1",
          bool(true),
          elaborate(parse_exp("[1,2,3] != [2,1]")),
        );
        evaluation_test(
          "Equal List 2",
          bool(true),
          elaborate(parse_exp("[true, false] == [true, false]")),
        );
        evaluation_test(
          "Equal Tuples 1",
          bool(true),
          elaborate(parse_exp("(false, \"\") == (false, \"\")")),
        );
        evaluation_test(
          "Equal Tuples 2",
          bool(false),
          elaborate(parse_exp("(false, \"\") == (false, \"str\")")),
        );
        evaluation_test(
          "Equal LabTuples 1",
          bool(true),
          elaborate(
            parse_exp(
              "(\"str\", x= false, y= 1) == (\"str\", x= false, y= 1)",
            ),
          ),
        );
        evaluation_test(
          "Equal LabTuples 2",
          bool(false),
          elaborate(parse_exp("(a= false, b= 1) == (a= false, b= 2)")),
        );
        evaluation_test(
          "TypFun Equality 1",
          bool(true),
          elaborate(
            parse_exp(
              "let f = typfun X -> let x: A+B(X) = A in x in f@<Int> == f@<Int>",
            ),
          ),
        );
        evaluation_test(
          "Equal Type Constructors 1",
          bool(false),
          elaborate(parse_exp("type T = +A+B(Int) in A == B(1)")),
        );
        evaluation_test(
          "Equal Type Constructors 2",
          bool(true),
          elaborate(parse_exp("type T = +A+B(Int) in A == A")),
        );
        evaluation_test(
          "Equal Type Constructors 3",
          bool(false),
          elaborate(parse_exp("type T = +A+B(Int) in B(2) == B(1)")),
        );
        evaluation_test(
          "Different constructors with payloads of different types, ==",
          bool(false),
          elaborate(
            parse_exp("type T = +A(Int)+B(Bool) in A(1) == B(true)"),
          ),
        );
        evaluation_test(
          "Different constructors with payloads of different types, !=",
          bool(true),
          elaborate(
            parse_exp("type T = +A(Int)+B(Bool) in A(1) != B(true)"),
          ),
        );
        evaluation_test(
          "Indet Variables in sum constructors",
          ~ignore_constructor_types=true,
          parse_exp("C(x : Int) == C(x : Int)"),
          elaborate(parse_exp("type T = +C(Int) in C(x) == C(x)")),
        );
      },
    ),
    test_case(
      "A decided unequal element decides == even alongside an indeterminate one",
      `Quick,
      () => {
        let evaluates_to = (expected, src) =>
          evaluation_test(src, bool(expected), elaborate(parse_exp(src)));
        evaluates_to(
          false,
          "type S = +A(?) in { let a = 0; let b = A(1) } == { let a = 1; let b = A(true) }",
        );
        evaluates_to(
          true,
          "type S = +A(?) in { let a = 0; let b = A(1) } != { let a = 1; let b = A(true) }",
        );
        evaluates_to(
          false,
          "type S = +A(?) in { let b = A(1); let a = 0 } == { let b = A(true); let a = 1 }",
        );
        evaluates_to(
          false,
          "type S = +A(?) in { let a = 0; let b = A(1) } == { let b = A(true); let a = 1 }",
        );
        evaluates_to(
          false,
          "type S = +A(?) in { let b = A(true); let a = 1 } == { let a = 0; let b = A(1) }",
        );
        evaluates_to(false, "type S = +A(?) in (0, A(1)) == (1, A(true))");
        evaluates_to(false, "type S = +A(?) in (A(1), 0) == (A(true), 1)");
        evaluates_to(
          false,
          "type S = +A(?)+B(Int) in [B(0), A(1)] == [B(1), A(true)]",
        );
        evaluates_to(
          false,
          "type S = +A(?)+B(Int) in [A(1), B(0)] == [A(true), B(1)]",
        );
        /* When the decided member is equal, an indeterminate sibling still leaves == stuck. */
        check(
          Alcotest.bool,
          "equal member + indeterminate member stays stuck",
          true,
          switch (
            DHExp.term_of(
              parse_and_evaluate(
                "type S = +A(?) in { let a = 0; let b = A(1) } == { let a = 0; let b = A(true) }",
              ),
            )
          ) {
          | BinOp(Poly(Equals), _, _) => true
          /* Any other root means the comparison itself did not stay stuck. */
          | _ => false
          },
        );
      },
    ),
    test_case(
      "== and float patterns compare bits, ==. is IEEE",
      `Quick,
      () => {
        let evaluates_to = (expected, src) =>
          evaluation_test(src, bool(expected), elaborate(parse_exp(src)));
        evaluates_to(true, "nan == nan");
        evaluates_to(true, "0.0 /. 0.0 == nan");
        evaluates_to(true, "-nan == nan");
        evaluates_to(false, "0.0 !=. -0.0");
        evaluates_to(true, "nan !=. nan");
        evaluates_to(false, "0.0 == -0.0");
        evaluates_to(true, "-0.0 == -0.0");
        evaluates_to(false, "[0.0] == [-0.0]");
        evaluates_to(false, "nan ==. nan");
        evaluates_to(true, "0.0 ==. -0.0");
        evaluates_to(
          false,
          "case 0.0 *. -1.0 | 0.0 => true | _ => false end",
        );
        evaluates_to(
          true,
          "case 0.0 *. -1.0 | -0.0 => true | _ => false end",
        );
        evaluates_to(
          false,
          "let nz = -1.0 in case nz | -0.0 => true | _ => false end",
        );
      },
    ),
    test_case("The stepper matches float patterns by bits", `Quick, () =>
      List.iter(
        ~f=
          ((expected, src)) =>
            check(
              step_limited,
              src,
              LimitedCompleted((bool(expected), EvaluatorState.empty)),
              full_small_step_reduction(elaborate(parse_exp(src))),
            ),
        [
          (false, "case 0.0 *. -1.0 | 0.0 => true | _ => false end"),
          (true, "case 0.0 *. -1.0 | -0.0 => true | _ => false end"),
          (true, "case 0.0 | 0.0 => true | _ => false end"),
        ],
      )
    ),
    test_case(
      "Polymorphic Equality Type Inconsistency Dynamics",
      `Quick,
      () => {
        evaluation_test(
          ~ignore_dynamic_errors=true,
          "Hidden inconsistency caught in dynamics",
          dynamic_error_hole(elaborate(parse_exp("1 == 1.")), Incomparable),
          elaborate(parse_exp("let x: ? = 1 in let y: ? = 1. in x == y")),
        );
        evaluation_test(
          ~ignore_dynamic_errors=true,
          "Hidden containing arrow caught in dynamics",
          dynamic_error_hole(
            elaborate(parse_exp("(fun x -> x) == (fun x -> x)")),
            Incomparable,
          ),
          elaborate(parse_exp("let f = fun x -> x in f == f")),
        );
        evaluation_test(
          ~ignore_dynamic_errors=true,
          "Labeled tuple with different labels",
          dynamic_error_hole(
            elaborate(parse_exp("(a=1, b=2) == (a=1, c=2)")),
            Incomparable,
          ),
          elaborate(parse_exp("(a=1, b=2) == (a=1, c=2)")),
        );
        evaluation_test(
          ~ignore_dynamic_errors=true,
          "Labeled tuple with rearragned labels",
          dynamic_error_hole(
            elaborate(parse_exp("(a=1, b=2) == (b=2, a=1)")),
            Incomparable,
          ),
          elaborate(parse_exp("(a=1, b=2) == (b=2, a=1)")),
        );
        evaluation_test(
          ~ignore_dynamic_errors=true,
          "Typfun is not comparable",
          ~ignore_constructor_types=true,
          dynamic_error_hole(
            elaborate(parse_exp("(typfun X -> 1) == (typfun X -> 1)")),
            Incomparable,
          ),
          elaborate(parse_exp("let f = typfun X -> 1 in f == f")),
        );
        evaluation_test(
          ~ignore_dynamic_errors=true,
          "Hidden containing arrow in tuple caught in dynamics",
          ~ignore_constructor_types=true,
          dynamic_error_hole(
            elaborate(parse_exp("type T2 = +A(Int->Int)+B in B == B")),
            Incomparable,
          ),
          elaborate(
            parse_exp(
              "type T2 = +A(Int->Int)+B in let b1 : ? = B in b1 == b1",
            ),
          ),
        );
        /* A generic sum instantiated with a function type: the stored
           constructor types must be instantiated too, or the guard misses
           the function and different constructors are judged unequal. The
           comparison is incomparable, so it is stuck rather than decided. */
        let generic_sum =
          "let a = typfun X -> fun (x : X) -> let y : +A(X)+B(X) = A(x) in y in "
          ++ "let b = typfun X -> fun (x : X) -> let y : +A(X)+B(X) = B(x) in y in ";
        let stuck = (msg, s) =>
          check(
            Alcotest.bool,
            msg,
            true,
            switch (DHExp.term_of(parse_and_evaluate(s))) {
            | BinOp(Poly(Equals), _, _) => true
            /* Anything else means `==` was decided (a Bool) or the term
               evaluated to some other form, neither of which is stuck. */
            | _ => false
            },
          );
        stuck(
          "Generic sum at a function type, different constructors",
          generic_sum
          ++ "a@<Int -> Int>(fun x -> x) == b@<Int -> Int>(fun x -> x)",
        );
        stuck(
          "Generic sum at a function type, same constructor",
          generic_sum
          ++ "a@<Int -> Int>(fun x -> x) == a@<Int -> Int>(fun x -> x)",
        );
        evaluation_test(
          "Generic sum at Int, different constructors",
          bool(false),
          elaborate(parse_exp(generic_sum ++ "a@<Int>(1) == b@<Int>(2)")),
        );
      },
    ),
  ],
);
