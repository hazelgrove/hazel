open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let filter_matches = (pattern, program) =>
  FilterMatcher.matches_exp(
    ~denv=Environment.empty,
    parse_exp(program),
    ~fenv=Environment.empty,
    parse_exp(pattern),
  );

let filter_test = (pattern, program, expected) =>
  test_case("filter " ++ pattern ++ " on " ++ program, `Quick, () =>
    check(bool, "matches", expected, filter_matches(pattern, program))
  );

let tests = (
  "Evaluator.Stepper",
  [
    test_case(
      "Simple arithmetic",
      `Quick,
      () => {
        open IdTagged.FreshGrammar.Exp;
        let result =
          full_small_step_reduction(
            bin_op(Float(Plus), float(1.), float(2.)),
          );

        Alcotest.check(
          step_limited,
          "1. +. 2. = 3.",
          LimitedCompleted((float(3.), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case(
      "Simple arithmetic with unboxing",
      `Quick,
      () => {
        open IdTagged.FreshGrammar;
        open Exp;
        let result =
          full_small_step_reduction(
            ap(
              Forward,
              fn(
                Pat.var("x"),
                bin_op(Int(Plus), var("x"), int(1)),
                None,
                None,
              ),
              int(5),
            ),
          );

        Alcotest.check(
          step_limited,
          "(fun x -> x + 1)(5)",
          LimitedCompleted((int(6), EvaluatorState.empty)),
          result,
        );
      },
    ),
    test_case("Single step ascription of list", `Quick, () => {
      check(
        option(dhexp_typ),
        "let x  =[1,2,3,4] : [Int] in x -> let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x",
        Some(
          parse_exp({|let x = [1 : Int, 2 : Int, 3 : Int, 4 : Int] in x|}),
        ),
        single_step(
          elaborate(parse_exp({|let x  =[1,2,3,4] : [Int] in x|})),
        ),
      )
    }),
    test_case(
      "a theorem doesn't hide a variable of its name",
      `Quick,
      () => {
        let program = "let t = 5 in theorem t = 1 == 1 proof step in t + 1";
        check(
          step_limited,
          program,
          LimitedCompleted((
            IdTagged.FreshGrammar.Exp.int(6),
            EvaluatorState.empty,
          )),
          full_small_step_reduction(elaborate(parse_exp(program))),
        );
      },
    ),
    filter_test("$e + $e", "1 + (2 + 3)", true),
    filter_test("$v + $v", "1 + 2", true),
    filter_test("$v + $v", "1 + (2 + 3)", false),
    filter_test("$x + 1", "2 + 1", false),
  ],
);
