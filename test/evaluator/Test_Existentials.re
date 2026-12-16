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

let test_witness_on_other_goal_is_marked = () => {
  let (pm, proof) =
    run({|theorem t = 1 == 1 proof witness 3 => rewrite refl end in t|});
  marked(pm, proof, ExpectedExistsGoal);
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
      "witness: a goal that isn't an exists is marked",
      `Quick,
      test_witness_on_other_goal_is_marked,
    ),
  ],
);
