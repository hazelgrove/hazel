open Alcotest;
open Language;
open Poly;

let tests = (
  "PatternMatch",
  IdTagged.FreshGrammar.[
    test_case(
      "Labeled Tuple with casts",
      `Quick,
      () => {
        let pat =
          Pat.(
            tuple_entries([
              labeled(
                LabelName.of_literal("var"),
                var(Var.of_literal("a")),
              ),
              labeled(
                LabelName.of_literal("val"),
                var(Var.of_literal("b")),
              ),
            ])
          );
        let expression =
          Exp.(
            asc(
              tuple_entries([
                labeled(
                  LabelName.of_literal("var"),
                  asc(
                    string("get_acne"),
                    Language.Typ.compute(
                      Language.Ctx.empty,
                      Typ.unknown(Internal),
                    ),
                  ),
                ),
                labeled(
                  LabelName.of_literal("val"),
                  asc(
                    bool(true),
                    Language.Typ.compute(
                      Language.Ctx.empty,
                      Typ.unknown(Internal),
                    ),
                  ),
                ),
              ]),
              Language.Typ.compute(
                Language.Ctx.empty,
                Typ.(
                  prod_entries([
                    labeled(
                      LabelName.of_literal("var"),
                      unknown(SynSwitch),
                    ),
                    labeled(
                      LabelName.of_literal("val"),
                      unknown(SynSwitch),
                    ),
                  ])
                ),
              ),
            )
          );
        let matches: PatternMatch.match_result =
          PatternMatch.matches(Util.Id.Map.empty, pat, expression).matches;

        let equal_match_result =
            (r1: PatternMatch.match_result, r2: PatternMatch.match_result)
            : bool =>
          switch (r1, r2) {
          | (DoesNotMatch, DoesNotMatch) => true
          | (IndetMatch, IndetMatch) => true
          | (Matches(env1), Matches(env2)) =>
            List.equal(
              Environment.equal_binding(Language.Exp.fast_equal),
              List.sort(~compare, env1),
              List.sort(~compare, env2),
            )
          | _ => false
          };

        check(
          testable(PatternMatch.pp_match_result, equal_match_result),
          "Labeled Tuple with casts",
          Matches([
            (Var.of_literal("b"), Exp.(bool(true))),
            (Var.of_literal("a"), Exp.(string("get_acne"))),
          ]),
          matches,
        );
      },
    ),
  ],
);
