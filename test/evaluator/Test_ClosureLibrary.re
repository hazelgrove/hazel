open Alcotest;
open Language;
open Test_ProofMap.Harness;

/* Every closed instance of a closure lemma of Axioms.re (the whole `==>`
 * statement at literals) evaluates to true, so a `have` of one with no
 * subproof discharges as `Evaluated`. Two instances per lemma, with the
 * boundary cases a negative factor for `nonzero_mul` and a zero exponent
 * for `pow_pos`. */

let closed_instance = (name: string, fact: string): string =>
  "theorem "
  ++ name
  ++ " = 1 == 1 proof have h = "
  ++ fact
  ++ " proof ? => at 1 == 1 do rewrite refl end end in "
  ++ name;

let instances: list((string, string)) = [
  ("nonzero_of_pos_at_7", "7 > 0 ==> 7 != 0"),
  ("nonzero_of_pos_at_1", "1 > 0 ==> 1 != 0"),
  ("nonzero_of_neg_at_neg3", "-3 < 0 ==> -3 != 0"),
  ("nonzero_of_neg_at_neg1", "-1 < 0 ==> -1 != 0"),
  ("nonzero_mul_at_2_3", "2 != 0 ==> 3 != 0 ==> 2 * 3 != 0"),
  ("nonzero_mul_at_neg2_5", "-2 != 0 ==> 5 != 0 ==> -2 * 5 != 0"),
  ("pos_mul_at_2_3", "2 > 0 ==> 3 > 0 ==> 2 * 3 > 0"),
  ("pos_mul_at_1_1", "1 > 0 ==> 1 > 0 ==> 1 * 1 > 0"),
  ("pos_add_at_2_3", "2 > 0 ==> 3 > 0 ==> 2 + 3 > 0"),
  ("pos_add_at_1_7", "1 > 0 ==> 7 > 0 ==> 1 + 7 > 0"),
  ("pow_pos_at_2_3", "2 > 0 ==> 3 >= 0 ==> 2 ** 3 > 0"),
  ("pow_pos_at_5_0", "5 > 0 ==> 0 >= 0 ==> 5 ** 0 > 0"),
];

let check_instance = ((name, fact)): unit => {
  let (pm, proof) = run_named(name, closed_instance(name, fact));
  check_mark_free(name, pm, proof);
  switch (ProofMap.obligations_of_proof(pm, proof)) {
  | [{discharge: Evaluated, _}] => ()
  | obs =>
    Alcotest.fail(
      name
      ++ ": expected exactly one Evaluated obligation, got "
      ++ String.concat(~sep=", ", List.map(~f=show_obligation, obs)),
    )
  };
  check_status(name ++ " is fully Proven", ProofMap.Proven, pm, proof);
};

let test_pow_succ = () => {
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = forall n: Int -> n >= 0 ==> 2 ** (1 + n) == 2 * 2 ** n proof assume h = n >= 0 => at 2 ** (1 + n) do rewrite pow_succ end end; rewrite refl end in t",
    );
  switch (ProofMap.full_status_of_proof(pm, proof)) {
  | Proven => ()
  | ProvenModulo(_)
  | Refuted
  | Incomplete => Alcotest.fail("not proven")
  };
};

let tests = (
  "Evaluator.ClosureLibrary",
  [
    test_case("closed instances evaluate to true", `Quick, () =>
      List.iter(~f=check_instance, instances)
    ),
    test_case(
      "pow_succ unfolds a power with a variable exponent",
      `Quick,
      test_pow_succ,
    ),
  ],
);
