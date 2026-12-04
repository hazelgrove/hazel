open Language;
open Test_Statics_Prelude;
open Alcotest;
let tests = (
  "Statics.Fixpoint",
  [
    test_case("Fixpoint with no arguments", `Quick, () => {
      annotated_tree_test(
        "fix () -> []", TempGrammar.Typ.(prod([])), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            fix_f(
              Pat.tuple([]),
              tag(
                Marks([
                  ExpectationMismatch({
                    ana: TempGrammar.Typ.prod([]),
                    syn:
                      TempGrammar.Typ.list(
                        TempGrammar.Typ.unknown(Internal),
                      ),
                  }),
                ]),
                list_lit([]),
              ),
              None,
            )
          )
        )
      )
    }),
  ],
);
