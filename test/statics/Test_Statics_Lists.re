open Test_Statics_Prelude;
open FTemp;
open Alcotest;
open Typ;

let tests = (
  "Statics.Lists",
  [
    test_case("A @ A", `Quick, () => {
      annotated_tree_test(
        "A @ A",
        list(unknown(Internal)),
        FIError.Exp.(
          let a =
            constructor(
              ~ann=
                Some(
                  Marks([
                    FreeConstructor(Language.Constructor.of_literal("A")),
                  ]),
                ),
              Language.Constructor.of_literal("A"),
              (),
            );
          list_concat(a, a)
        ),
      )
    }),
    test_case("Free variable list concatenation", `Quick, () => {
      annotated_tree_test(
        "a @ a",
        list(unknown(Internal)),
        FIError.Exp.(
          let a =
            var(
              ~ann=Some(Marks([Free(Language.Var.of_literal("a"))])),
              Language.WrittenVar.of_literal("a"),
            );
          list_concat(a, a)
        ),
      )
    }),
    inconsistent_typecheck(
      "list cons inconsistent tail",
      {|1::["str"]|} |> parse_exp,
    ),
    fully_consistent_typecheck(
      "list cons consistent tail",
      {|1::[2]|},
      Some(list(int())),
    ),
    /* Marks are left unconstrained here: the missing mark is #2305. */
    synthesizes(
      "list of inconsistent types synthesizes a list of unknown (#1716)",
      {|[1, ""]|},
      Some(list(unknown(Internal))),
    ),
  ],
);
