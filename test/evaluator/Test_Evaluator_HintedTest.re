/* The hint a test reports. */

open Alcotest;
open Language;
open Test_Evaluator_Prelude;

let elaborate = (code: string): Exp.t =>
  snd(
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Operators.default_mode)),
      parse_exp(code),
    ),
  );

/* Elaborated by statics first, as a program is before it runs. */
let hints = (code: string): list(option(string)) => {
  let (_, state) =
    Evaluator.evaluate(~env=Builtins.env_for_evaluator(), elaborate(code));
  TestMap.hints(TestMap.to_list(EvaluatorState.get_tests(state)));
};

let evaluation_elab = (code: string, expected: Exp.t) =>
  check(dhexp_typ, code, expected, elaborate(code));

let hint_case = (name, code, expected) =>
  test_case(name, `Quick, () =>
    check(list(option(string)), code, expected, hints(code))
  );

let tests = (
  "Evaluator.HintedTest",
  [
    hint_case("a literal", {|hint "a" test false end|}, [Some("a")]),
    hint_case(
      "a parenthesized literal",
      {|hint (("a")) test false end|},
      [Some("a")],
    ),
    hint_case(
      "a projected literal",
      {|hint ^^text("a") test false end|},
      [Some("a")],
    ),
    hint_case("a test with no hint", "test false end", [None]),
    hint_case("an empty hole", "hint ? test false end", [None]),
    hint_case(
      "an expression of type String",
      {|hint "a" ++ "b" test false end|},
      [None],
    ),
    test_case("a hint that is not a literal elaborates to a hole", `Quick, () =>
      evaluation_elab(
        {|hint "a" ++ "b" test false end|},
        IdTagged.FreshGrammar.Exp.(hinted_test(bool(false), empty_hole())),
      )
    ),
  ],
);
