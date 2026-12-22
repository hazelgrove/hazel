open Alcotest;
open Language;
open Test_ProofMap.Harness;

let body_of = (p: Proof.t): Proof.t =>
  switch (p.term) {
  | Witness(_, body) => body
  | _ => Alcotest.fail("expected the proof to be a witness node")
  };

let marked = (pm, proof, mark: ProofMark.t) =>
  Alcotest.check(
    bool,
    ProofMark.show(mark) ++ " is emitted",
    true,
    has_mark_kind(pm, proof, m =>
      String.equal(ProofMark.show(m), ProofMark.show(mark))
    ),
  );

let test_witness_instantiates_goal = () => {
  let (pm, proof) =
    run(
      {|theorem t = exists (k : Int) -> 2 * k == 6 proof witness 3 => algebra true end in t|},
    );
  check_exp(
    "the body proves the instance",
    "2 * 3 == 6",
    incoming_of(pm, body_of(proof)),
  );
  check_proven("the theorem is proven", pm, proof);
};

let test_witness_a_quantified_variable = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall (x : Int) -> exists (y : Int) -> y == x proof witness x => rewrite refl end in t|},
    );
  check_proven("a quantified variable is standard", pm, proof);
};

let test_wrong_witness_does_not_prove = () => {
  let (pm, proof) =
    run(
      {|theorem t = exists (k : Int) -> 2 * k == 6 proof witness 4 => step in t|},
    );
  Alcotest.check(
    option(bool),
    "the theorem is not proven",
    None,
    ProofMap.status_of_proof(pm, proof),
  );
};

let test_witness_needs_standard_value = () => {
  let (pm, proof) =
    run(
      {|let loop = fix f -> fun (x : Int) -> f(x) in theorem t = exists (k : Int) -> k == k proof witness loop(0) => rewrite refl end in t|},
    );
  check_obligation_count("the witness must be standard", 1, pm, proof);
};

let test_evaluated_disjunction_is_a_quantified_goal = () => {
  let (pm, proof) =
    run(
      {|theorem t = false || (exists (k : Int) -> 2 * k == 6) proof evaluate; witness 3 => algebra true end in t|},
    );
  check_proven("an exists is the goal", pm, proof);
  let (pm, proof) =
    run(
      {|theorem t = false || (forall (n : Int) -> n + 0 == n) proof evaluate; forall n => algebra true end in t|},
    );
  check_proven("a forall is the goal", pm, proof);
};

let test_witness_on_other_goal_is_marked = () => {
  let (pm, proof) =
    run({|theorem t = 1 == 1 proof witness 3 => rewrite refl end in t|});
  marked(pm, proof, ExpectedExistsGoal);
};

let six = {|theorem six = exists (k : Int) -> 6 == k proof witness 6 => rewrite refl end in |};

let test_obtain_uses_the_fact = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall (n : Int) -> (exists (k : Int) -> n == k) ==> exists (j : Int) -> n == j proof assume h = exists (k : Int) -> n == k => obtain k with hk = h => witness k => at n do rewrite hk end end; rewrite refl end in t|},
    );
  check_proven("the theorem is proven", pm, proof);
};

let test_obtain_cites_a_theorem = () => {
  let (pm, proof) =
    run_named(
      "t",
      six
      ++ {|theorem t = exists (j : Int) -> 6 == j proof obtain k with hk = six => witness k => at 6 do rewrite hk end end; rewrite refl end in t|},
    );
  check_proven("the theorem is proven", pm, proof);
};

let test_obtain_variable_in_goal_is_marked = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall (k : Int) -> (exists (j : Int) -> k == 2 * j) ==> k == k proof assume e = exists (j : Int) -> k == 2 * j => obtain k with hk = e => rewrite refl end in t|},
    );
  marked(pm, proof, BinderCaptures({var: "k"}));
};

let test_obtain_variable_in_fact_is_marked = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall (n : Int) -> (exists (k : Int) -> n < k) ==> 0 == 0 proof assume e = exists (k : Int) -> n < k => obtain n with hn = e => rewrite refl end in t|},
    );
  marked(pm, proof, BinderCaptures({var: "n"}));
};

let test_obtain_from_other_fact_is_marked = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall (n : Int) -> n == 1 ==> n == 1 proof assume h = n == 1 => obtain k with hk = h => at n do rewrite h end end in t|},
    );
  marked(pm, proof, ExpectedExistsFact);
};

let tests = (
  "Existentials",
  [
    test_case(
      "witness: the body proves the instance",
      `Quick,
      test_witness_instantiates_goal,
    ),
    test_case(
      "witness: a quantified variable",
      `Quick,
      test_witness_a_quantified_variable,
    ),
    test_case(
      "witness: a wrong witness does not prove",
      `Quick,
      test_wrong_witness_does_not_prove,
    ),
    test_case(
      "witness: the value must be standard",
      `Quick,
      test_witness_needs_standard_value,
    ),
    test_case(
      "evaluating `false || P` leaves a quantified P as the goal",
      `Quick,
      test_evaluated_disjunction_is_a_quantified_goal,
    ),
    test_case(
      "witness: a goal that isn't an exists is marked",
      `Quick,
      test_witness_on_other_goal_is_marked,
    ),
    test_case(
      "obtain: the body uses the fact",
      `Quick,
      test_obtain_uses_the_fact,
    ),
    test_case(
      "obtain: from a cited theorem",
      `Quick,
      test_obtain_cites_a_theorem,
    ),
    test_case(
      "obtain: a variable already in the goal is marked",
      `Quick,
      test_obtain_variable_in_goal_is_marked,
    ),
    test_case(
      "obtain: a variable already in the fact is marked",
      `Quick,
      test_obtain_variable_in_fact_is_marked,
    ),
    test_case(
      "obtain: a fact that isn't an exists is marked",
      `Quick,
      test_obtain_from_other_fact_is_marked,
    ),
  ],
);
