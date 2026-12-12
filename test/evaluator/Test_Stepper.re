open Alcotest;
open Language;
open Test_Evaluator_Prelude;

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
    /* The list is evaluated before its cast is pushed in, and a value that
       already has the type sheds the cast in one step. */
    test_case("Single step ascription of list", `Quick, () => {
      check(
        option(dhexp_typ),
        "let x  =[1,2,3,4] : [Int] in x -> let x = [1, 2, 3, 4] in x",
        Some(parse_exp({|let x = [1, 2, 3, 4] in x|})),
        single_step(
          elaborate(parse_exp({|let x  =[1,2,3,4] : [Int] in x|})),
        ),
      )
    }),
    /* A call through an arrow cast is one step: the function is called on
       the cast argument and its result is cast, with no separate step that
       first pushes the casts into the call. (A builtin, since a lambda
       would absorb the cast into its parameter and body.) */
    test_case("Single step call through an arrow cast", `Quick, () => {
      check(
        option(dhexp_typ),
        "(string_length : String -> Int)(\"ab\") -> 2 : Int",
        Some(parse_exp({|2 : Int|})),
        single_step(
          IdTagged.FreshGrammar.(
            Exp.ap(
              Forward,
              Exp.asc(
                Exp.builtin_fun("string_length"),
                Typ.arrow(Typ.string(), Typ.int()),
              ),
              Exp.string("ab"),
            )
          ),
        ),
      )
    }),
  ],
);
