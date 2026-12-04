open Language;
open Test_Statics_Prelude;
open Alcotest;
open TempGrammar;
open Typ;

let tests = (
  "Statics.Void",
  [
    fully_consistent_typecheck(
      "Void absurd eliminator",
      {|
let diverge : () -> Void =
  fun () -> diverge()
in
let absurd : Void -> Int =
  fun v -> case v end
in
absurd(diverge())
      |},
      Some(int()),
    ),
    fully_consistent_typecheck(
      "empty case synthesizes unknown",
      "fun v : Void -> case v end",
      Some(arrow(sum([]), unknown(Internal))),
    ),
    test_case("cannot inhabit Void", `Quick, () =>
      annotated_tree_test("let v : Void = 1 in v", sum([]), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            let_(
              Pat.(asc(var("v"), Typ.(sum([])))),
              tag(
                TempGrammar.Typ.(
                  Marks([
                    ExpectationMismatch({
                      ana: sum([]),
                      syn: int(),
                    }),
                  ])
                ),
                int(1),
              ),
              var("v"),
            )
          )
        )
      )
    ),
    test_case("shadows base type Void", `Quick, () =>
      annotated_tree_test("type Void = ? in ?", unknown(Internal), ({tag}) =>
        IdTagged.FreshGrammar.(
          Exp.(
            ty_alias(
              tag(
                Marks([TPatShadowsType("Void", BaseTyp)]),
                TPat.var("Void"),
              ),
              Typ.(unknown(Hole(EmptyHole))),
              empty_hole(),
            )
          )
        )
      )
    ),
  ],
);
