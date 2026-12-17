open Alcotest;
open Language;
open Test_ProofMap.Harness;
open Poly;

/* A fact that is a proposition `P` rather than an equation is cited as
 * the rule `P == true`. */

let reaches_true = (pm, proof) =>
  ProofMap.status_of_proof(pm, proof) == Some(true);

let lemma = {|theorem succ_gt = forall x: Int -> x + 1 > x proof ? in
|};

let test_fact_rewrites_to_true = () => {
  let (pm, proof) =
    run_named(
      "t",
      lemma ++ {|theorem t = 3 + 1 > 3 proof rewrite succ_gt end in t|},
    );
  check(bool, "the goal reaches true", true, reaches_true(pm, proof));
};

let test_rewriteleft_rewrites_true_to_the_fact = () => {
  let (pm, proof) =
    run_named(
      "t",
      lemma
      ++ {|theorem t = (3 + 1 > 3) == true proof at true do rewriteleft succ_gt with x = 3 end end; rewrite refl end in t|},
    );
  check(bool, "the goal reaches true", true, reaches_true(pm, proof));
};

let test_premise_of_a_proposition_rule = () => {
  let (pm, proof) =
    run_named(
      "t",
      {|theorem gt = forall x: Int -> x > 1 ==> x + 0 > 1 proof assume h = x > 1 => at x + 0 do algebra x end end; rewrite h end in
theorem t = forall y: Int -> y + 0 > 1 proof rewrite gt end in t|},
    );
  switch (ProofMap.obligations_of_proof(pm, proof)) {
  | [ob] => check_exp("the premise", "y > 1", ob.goal)
  | _ => Alcotest.fail("expected one obligation")
  };
};

let tests = (
  "Evaluator.BoolFacts",
  [
    test_case(
      "a proposition fact rewrites itself to true",
      `Quick,
      test_fact_rewrites_to_true,
    ),
    test_case(
      "rewriteleft rewrites a named true to the fact",
      `Quick,
      test_rewriteleft_rewrites_true_to_the_fact,
    ),
    test_case(
      "a proposition rule's premise is an obligation",
      `Quick,
      test_premise_of_a_proposition_rule,
    ),
  ],
);
