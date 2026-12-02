open Alcotest;
open Test_Statics_Prelude;
open FTemp;
open Typ;

let tests = (
  "Statics.Functions",
  [
    fully_consistent_typecheck(
      "Function with unknown param",
      "fun x -> 4 + 5",
      Some(Typ.(arrow(unknown(Internal), int()))),
    ),
    fully_consistent_typecheck(
      "Function with known param",
      "fun x : Int -> 4 + 5",
      Some(arrow(int(), int())),
    ),
    fully_consistent_typecheck(
      "Function with labeled param",
      "fun (a=x) -> 4",
      Some(
        arrow(
          prod_entries([
            labeled(Language.LabelName.of_literal("a"), unknown(Internal)),
          ]),
          int(),
        ),
      ),
    ),
    fully_consistent_typecheck(
      "bifunction",
      "fun x : Int, y: Int -> x + y",
      Some(arrow(prod([int(), int()]), int())),
    ),
    fully_consistent_typecheck(
      "bifunction",
      "fun x : Int, y: Int -> x + y",
      Some(arrow(prod([int(), int()]), int())),
    ),
    fully_consistent_typecheck(
      "function application",
      "float_of_int(1)",
      Some(float()),
    ),
    fully_consistent_typecheck(
      "function deferral",
      "string_sub(\"hello\", 1, _)",
      Some(arrow(int(), string())),
    ),
    fully_consistent_typecheck(
      "Fixpoint in function position",
      {|(fix f : (Int -> Int) -> fun x -> x + 1)(3)|},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "Deferrals applied to known type",
      {|string_sub(_, 2, 3)|},
      Some(arrow(string(), string())),
    ),
    fully_consistent_typecheck(
      "Deferrals applied to unknown type",
      {|?(1, _, _)|},
      Some(
        arrow(
          prod([unknown(Internal), unknown(Internal)]),
          unknown(Internal),
        ),
      ),
    ),
    test_case("Wrong number of deferrals", `Quick, () =>
      annotated_tree_test(
        {|string_sub(_, _, 2, 3)|},
        unknown(Internal),
        FIError.Exp.(
          deferred_ap(
            ~ann=
              Some(
                Marks([
                  IsBadPartialAp(
                    ArityMismatch({
                      expected: 3,
                      actual: 4,
                    }),
                  ),
                ]),
              ),
            var(Language.WrittenVar.of_literal("string_sub")),
            [deferral(), deferral(), int(2), int(3)],
          )
        ),
      )
    ),
    test_case("Unknown arg could be any arity for deferrals", `Quick, () =>
      annotated_tree_test(
        {|(? : (? -> ?))(1, _, _)|},
        arrow(
          prod([unknown(Internal), unknown(Internal)]),
          unknown(Internal),
        ),
        FIError.(
          Exp.(
            deferred_ap(
              asc(
                empty_hole(),
                Typ.(
                  arrow(
                    unknown(Hole(EmptyHole)),
                    unknown(Hole(EmptyHole)),
                  )
                ),
              ),
              [int(1), deferral(), deferral()],
            )
          )
        ),
      )
    ),
    test_case("Deferral outside of function args", `Quick, () =>
      annotated_tree_test(
        {|1 + _|},
        int(),
        FIError.Exp.(
          bin_op(
            Int(Plus),
            int(1),
            deferral(~ann=Some(Marks([IsDeferral])), ()),
          )
        ),
      )
    ),
    /* As an argument, `_` would be a deferral, so a piped one is held in
       parentheses, where it is a stray one (marked, as `(_)` is) */
    test_case("Deferral piped into a function", `Quick, () =>
      annotated_tree_test(
        ~source={|_ |> (fun x -> x)|},
        "_ |> (fun x -> x)",
        unknown(Internal),
        FIError.Exp.(
          ap(
            Reverse,
            parens(
              fun_(
                FIError.Pat.var(Language.WrittenVar.of_literal("x")),
                var(Language.WrittenVar.of_literal("x")),
                (),
                (),
              ),
            ),
            parens(
              ~ann=Some(Marks([IsDeferral])),
              deferral(~ann=Some(Marks([IsDeferral])), ()),
            ),
          )
        ),
      )
    ),
  ],
);
