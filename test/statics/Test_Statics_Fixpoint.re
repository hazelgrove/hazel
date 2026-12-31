open Test_Statics_Prelude;
open Alcotest;
let tests = (
  "Statics.Fixpoint",
  [
    test_case(
      "The type of a fix is the outer one on its binder, not that of its name",
      `Quick,
      () => {
        let fix = {|fix ((f : Int -> Int) : Any) -> fun n -> "x"|};
        check(
          int,
          "errors",
          0,
          List.length(errors(statics(parse_exp(fix)))),
        );
        Test_Evaluator_Prelude.parse_and_evaluate_test(
          {|"x"|},
          "(" ++ fix ++ ")(0)",
        );
      },
    ),
    test_case("Fixpoint with no arguments", `Quick, () => {
      annotated_tree_test(
        "fix () -> []",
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
                        is_undecided: false,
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
