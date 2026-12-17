open Alcotest;
open Language;
open Poly;

module Status = Web.Obligations.Status;

/* A theorem's obligations as its header shows them: the status, with its
 * count of open conditions. */

let eval_with_proof = Test_ProofMap.eval_with_proof;
let proof_of = Test_ProofMap.proof_of;
let check_exp = Test_ProofMap.check_exp;

let run = Test_ProofMap.run;

let bool_check = (msg, expected, actual) =>
  Alcotest.check(Alcotest.bool, msg, expected, actual);

let int_check = (msg, expected, actual) =>
  Alcotest.check(Alcotest.int, msg, expected, actual);

let str_check = (msg, expected, actual) =>
  Alcotest.check(Alcotest.string, msg, expected, actual);

/* A sample program with two obligations in its proof, the premises of
 * its two `gt` steps:
 *
 *   z > 1   Pending    (open; nothing in scope covers it)
 *   2 > 1   Evaluated  (ground; closed evaluation)
 */
let gt = {|theorem gt = forall x: Int -> x > 1 ==> x + 0 == x proof ? in
|};
let repro =
  gt
  ++ {|theorem t = forall z: Int -> z + 0 + (2 + 0) == z + 2
proof at z + 0 do rewrite gt end end; at 2 + 0 do rewrite gt end end; rewrite refl end
in t|};

/* --- status mapping ----------------------------------------------- */

/* The header's status: proven, or incomplete. */
let test_status = () => {
  let status = src => {
    let (pm, proof) = Test_ProofMap.Harness.run_named("t", src);
    Status.(label(of_proof(pm, proof)));
  };
  str_check(
    "proven",
    "proven",
    status(
      {|theorem t = 1 == 1 proof at 1 == 1 do rewrite refl end end in t|},
    ),
  );
  str_check("an open condition", "incomplete", status(repro));
  str_check(
    "a hole",
    "incomplete",
    status({|theorem t = 1 + 1 == 2 proof ? in t|}),
  );
  let score = src =>
    Web.NewTheorems.Model.get_score(
      Test_StepperView.Fixture.mk(src).cell.theorems,
    );
  let score_t = Alcotest.(option(pair(float(0.), float(0.))));
  Alcotest.check(
    score_t,
    "an open condition scores 0, as gt's hole does",
    Some((0., 2.)),
    score(repro),
  );
};

/* End to end: the repro theorem's goal reaches `true` but one obligation
 * is pending, so the theorem is Incomplete while the bool status stays
 * `Some(true)`. */
let test_repro_status_is_pending = () => {
  let (pm, proof) = Test_ProofMap.Harness.run_named("t", repro);
  bool_check(
    "Incomplete",
    true,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Incomplete,
  );
  int_check(
    "exactly one pending",
    1,
    List.length(ProofMap.pending_obligations(pm, proof)),
  );
  Alcotest.check(
    Alcotest.option(bool),
    "bool status is untouched",
    Some(true),
    ProofMap.status_of_proof(pm, proof),
  );
};

/* A proof with no obligations at all is plain Proven; a hole is
 * Incomplete. */
let test_status_proven_and_incomplete = () => {
  let (pm, proof) =
    run({|theorem t = 1 == 1 proof at 1 == 1 do rewrite refl end end in t|});
  bool_check(
    "obligation-free proof is Proven",
    true,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Proven,
  );
  let (pm, proof) = run({|theorem t = 1 + 1 == 2 proof ? in t|});
  bool_check(
    "hole proof is Incomplete",
    true,
    ProofMap.full_status_of_proof(pm, proof) == ProofMap.Incomplete,
  );
};

let tests = (
  "Obligations",
  [
    test_case("the header reads proven or incomplete", `Quick, test_status),
    test_case(
      "one pending obligation leaves a theorem incomplete",
      `Quick,
      test_repro_status_is_pending,
    ),
    test_case(
      "obligation-free and hole proofs are Proven / Incomplete",
      `Quick,
      test_status_proven_and_incomplete,
    ),
  ],
);
