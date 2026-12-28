open Test_Statics_Prelude;
open Alcotest;
let tests = (
  "Statics.Fixpoint",
  [
    test_case(
      "An inner binder type casts the result without marking the body",
      `Quick,
      () => {
        let fix = {|fix ((f : Int -> Int) : ?) => fun n => "x"|};
        check(
          int,
          "errors",
          0,
          List.length(errors(statics(parse_exp(fix)))),
        );
        Test_Evaluator_Prelude.parse_and_evaluate_test(
          {|"x" : Int|},
          "(" ++ fix ++ ")(0)",
        );
      },
    ),
    test_case("Fixpoint with no arguments", `Quick, () => {
      annotated_tree_test(
        "fix () => []",
        FTemp.Typ.(prod([])),
        FIError.(
          Exp.(
            fix_f(
              Pat.tuple([]),
              list_lit(
                ~ty=FIError.Typ.unknown(SynSwitch),
                ~ann=
                  Some(
                    Marks([
                      ExpectationMismatch({
                        ana: FTemp.Typ.prod([]),
                        syn: FTemp.Typ.list(FTemp.Typ.unknown(Internal)),
                        written_size: None,
                      }),
                    ]),
                  ),
                [],
              ),
              None,
            )
          )
        ),
      )
    }),
  ],
);
