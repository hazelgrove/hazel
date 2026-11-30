open Alcotest;
open Language;
open Poly;

/* Patterns met during evaluation. */
module DuringEvaluation = {
  open Language;
  open Test_Evaluator_Prelude;
  open Alcotest;
  open Test_Evaluator_Oracles;

  /* An `_` label reaches PatternMatch, which has to know it as well as Wild. */
  let repro_explicit_nonlabel_eval_crash =
    check_evaluates(~name="ExplicitNonlabel in PatternMatch", () =>
      parse_exp("{ type o^o = [String]; let _ = y; y @< _ > }")
    );

  let tests = [
    /* Statics accepts a parenthesized binder inside `(_=...)`, and
       elaboration turns it into `Tuple([Parens(x)])`: evaluation must bind
       `x` too. */
    test_case(
      "theorem (_=(x)) binds x",
      `Quick,
      () => {
        let (result, _) =
          Evaluator.evaluate(
            ~env=Builtins.env_init,
            elaborate(parse_exp("theorem (_=(x)) = true in x")),
          );
        switch (result.term) {
        | ProofObject(_) => ()
        | _ => fail("expected a proof, got " ++ Exp.show(result))
        };
      },
    ),
    repro_explicit_nonlabel_eval_crash,
  ];
};

let tests = (
  "PatternMatch",
  IdTagged.FreshGrammar.[
    test_case(
      "Labeled Tuple with casts",
      `Quick,
      () => {
        let pat =
          Pat.(
            tuple([
              tup_label(label("var"), var("a")),
              tup_label(label("val"), var("b")),
            ])
          );
        let expression =
          Exp.(
            asc(
              tuple([
                asc(
                  tup_label(
                    label("var"),
                    asc(string("get_acne"), Typ.unknown(Internal)),
                  ),
                  Typ.unknown(Internal),
                ),
                asc(
                  tup_label(
                    label("val"),
                    asc(bool(true), Typ.unknown(Internal)),
                  ),
                  Typ.unknown(Internal),
                ),
              ]),
              Typ.(
                prod([
                  tup_label(label("var"), unknown(SynSwitch)),
                  tup_label(label("val"), unknown(SynSwitch)),
                ])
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
            ("b", Exp.(bool(true))),
            ("a", Exp.(string("get_acne"))),
          ]),
          matches,
        );
      },
    ),
  ]
  @ DuringEvaluation.tests,
);
