open Language;
open Test_Evaluator_Prelude;
open Test_ProofMap.Harness;

let not_an_implication_goal: ProofMark.t => bool =
  fun
  | ExpectedImplicationGoal(_) => true
  | _ => false;

let check_assume_refused = src => {
  let (pm, proof) = run_named("bad", src);
  Alcotest.check(
    Alcotest.bool,
    "the assume is refused\n" ++ dump(pm, proof),
    true,
    has_mark_kind(pm, proof, not_an_implication_goal),
  );
};

let tests = (
  "FloatEquality",
  [
    Alcotest.test_case(
      "a proof that rewrites with `x == 0.0` holds at -0.0",
      `Quick,
      () => {
        let (pm, proof) =
          run_named(
            "t",
            "theorem t = forall x: Float -> x == 0.0 ==> 1.0 /. x == 1.0 /. 0.0 proof assume h = x == 0.0 => at x do rewrite h end end; rewrite refl end in t",
          );
        check_proven("t", pm, proof);
        evaluation_test(
          "t's statement at -0.0",
          IdTagged.FreshGrammar.Exp.bool(true),
          elaborate(
            parse_exp("let x = -0.0 in x == 0.0 ==> 1.0 /. x == 1.0 /. 0.0"),
          ),
        );
      },
    ),
    Alcotest.test_case(
      "assume doesn't take `x == 0.0` for the antecedent `x == -0.0`",
      `Quick,
      () =>
      check_assume_refused(
        "theorem bad = forall x: Float -> x == -0.0 ==> 1.0 /. x == 1.0 /. 0.0 proof at -0.0 do step end; assume h = x == 0.0 => at x do rewrite h end end; rewrite refl end in bad",
      )
    ),
    Alcotest.test_case(
      "assume h = doesn't take a definition that is 0.0 for -0.0", `Quick, () =>
      check_assume_refused(
        "let z = 0.0 in theorem bad = forall x: Float -> x == -0.0 ==> 1.0 /. x == 1.0 /. z proof at -0.0 do step end; assume h = x == z => at x do rewrite h end end; rewrite refl end in bad",
      )
    ),
  ],
);
