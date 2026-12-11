open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Poly;

module Status = Web.Obligations.Status;

/* A theorem's obligations as its header and side-condition circles show
 * them: the status, with its count of open conditions, and the goals as
 * written.
 *
 * Reuses the Test_ProofMap harness. */

let eval_with_proof = Test_ProofMap.eval_with_proof;
let proof_of = Test_ProofMap.proof_of;
let check_exp = Test_ProofMap.check_exp;

let run = (src: string): (ProofMap.t, Proof.t) => {
  let (state, _, elab) = src |> parse_exp |> eval_with_proof;
  (EvaluatorState.get_proof_map(state), proof_of(elab));
};

let bool_check = (msg, expected, actual) =>
  Alcotest.check(Alcotest.bool, msg, expected, actual);

let int_check = (msg, expected, actual) =>
  Alcotest.check(Alcotest.int, msg, expected, actual);

let contains_substring = (haystack: string, needle: string): bool => {
  let hl = String.length(haystack);
  let nl = String.length(needle);
  let rec go = i =>
    i
    + nl <= hl
    && (String.sub(haystack, ~pos=i, ~len=nl) == needle || go(i + 1));
  nl == 0 || go(0);
};

let str_check = (msg, expected, actual) =>
  Alcotest.check(Alcotest.string, msg, expected, actual);

/* A sample program with two obligations in its proof, the premises of
 * its two `gt` steps:
 *
 *   z > 1   Pending    (open; nothing in scope covers it)
 *   2 > 1   Evaluated  (ground; closed evaluation)
 */
let gt = {|theorem gt = forall x: Int -> x > 1 ==> x + 0 == x proof assume h = x > 1 => at x + 0 do algebra x end end; at x == x do rewrite refl end end in
|};
let repro =
  gt
  ++ {|theorem t = forall z: Int -> z + 0 + (2 + 0) == z + 2
proof at z + 0 do rewrite gt end end; at 2 + 0 do rewrite gt end end; rewrite refl end
in t|};

/* --- status mapping ----------------------------------------------- */

/* The header's status: proven; proven relying on the unfinished theorems
 * a proof cites, which aren't counted as gaps; or incomplete, with a
 * count of its open conditions. Only proven scores. */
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
  str_check(
    "relying",
    "proven*",
    status(
      {|theorem lemma = forall n: Int -> n + 0 == n proof ? in theorem t = 2 + 0 == 2 proof at 2 + 0 do rewrite lemma end end; rewrite refl end in t|},
    ),
  );
  let (pm, proof) =
    Test_ProofMap.Harness.run_named(
      "t",
      {|theorem lemma = forall n: Int -> n + 0 == n proof ? in theorem t = 2 + 0 == 2 proof at 2 + 0 do rewrite lemma end end; rewrite refl end in t|},
    );
  bool_check(
    "relying names what it assumes",
    true,
    Status.of_proof(pm, proof) == Status.Relying(["lemma"]),
  );
  str_check("an open condition", "incomplete · 1 open", status(repro));
  str_check(
    "a hole",
    "incomplete",
    status({|theorem t = 1 + 1 == 2 proof ? in t|}),
  );
  str_check(
    "refuted",
    "refuted",
    status({|theorem t = 1 + 1 == 3 proof at 1 + 1 do step end; step in t|}),
  );
  let score = src =>
    Web.Theorems.Model.get_score(
      Test_StepperView.Fixture.mk(src).cell.theorems,
    );
  let score_t = Alcotest.(option(pair(float(0.), float(0.))));
  Alcotest.check(
    score_t,
    "an open condition scores 0, beside the proven gt",
    Some((1., 2.)),
    score(repro),
  );
  /* Both theorems count; neither is proven outright. */
  Alcotest.check(
    score_t,
    "relying on an unfinished lemma scores 0",
    Some((0., 2.)),
    score(
      {|theorem lemma = forall n: Int -> n + 0 == n proof ? in theorem t = 2 + 0 == 2 proof at 2 + 0 do rewrite lemma end end; rewrite refl end in t|},
    ),
  );
};

/* End to end: the repro theorem's goal reaches `true` but one obligation
 * is pending, so the chip is the ProvenModulo one, while the bool status
 * stays `Some(true)`. */
let test_repro_status_is_proven_modulo = () => {
  let (pm, proof) = Test_ProofMap.Harness.run_named("t", repro);
  switch (ProofMap.full_status_of_proof(pm, proof)) {
  | ProvenModulo(obs) =>
    int_check("exactly one pending", 1, List.length(obs))
  | Proven => Alcotest.fail("expected ProvenModulo, got Proven")
  | Refuted => Alcotest.fail("expected ProvenModulo, got Refuted")
  | Incomplete => Alcotest.fail("expected ProvenModulo, got Incomplete")
  };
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

/* --- covering facts ------------------------------------------------- */

/* A Remote discharge recovers its covering fact from the obligation's own
 * recorded bindings: an open closed circle's justification names it. */
let test_remote_fact_is_the_covering_fact = () => {
  let (pm, proof) =
    Test_ProofMap.Harness.run_named(
      "t",
      gt
      ++ {|theorem t = forall y: Int -> y > 1 ==> y + 0 == y proof assume h = y > 1 => at y + 0 do rewrite gt end end; rewrite refl end in t|},
    );
  let obs = ProofMap.obligations_of_proof(pm, proof);
  List.iter(
    ~f=
      (ob: Obligation.t) =>
        switch (ob.discharge, Obligation.remote_fact(ob)) {
        | (Remote(_), Some((name, fact))) =>
          str_check("the hypothesis that covers it", "h", name);
          check_exp("the fact's statement", "y > 1", fact);
        | (Remote(_), None) =>
          Alcotest.fail("no covering fact recovered for a Remote discharge")
        | (Evaluated | Pending, fact) =>
          bool_check("only a Remote discharge has a fact", true, fact == None)
        },
    obs,
  );
  bool_check(
    "the program has a Remote discharge",
    true,
    List.exists(
      ~f=(ob: Obligation.t) => Obligation.remote_fact(ob) != None,
      obs,
    ),
  );
};

/* --- readable goals ------------------------------------------------ */

/* An obligation's goal is kept as written, naming the function rather
 * than carrying its body. */
let test_goal_is_as_written = () => {
  let src = {|let d = fun q -> q + 1 in
theorem t = forall y -> 1 == 1
proof have h = d(y) != 0 proof ? => at 1 == 1 do rewrite refl end end
in t|};
  let (pm, proof) = run(src);
  let obs = ProofMap.obligations_of_proof(pm, proof);
  int_check("one premise obligation", 1, List.length(obs));
  switch (obs) {
  | [ob] => check_exp("the goal is what was written", "d(y) != 0", ob.goal)
  | _ => ()
  };
};

let tests = (
  "Obligations",
  [
    test_case(
      "the header reads proven, proven* or incomplete with a count",
      `Quick,
      test_status,
    ),
    test_case(
      "one pending obligation makes a proven theorem ProvenModulo",
      `Quick,
      test_repro_status_is_proven_modulo,
    ),
    test_case(
      "obligation-free and hole proofs are Proven / Incomplete",
      `Quick,
      test_status_proven_and_incomplete,
    ),
    test_case(
      "a Remote discharge has its covering fact",
      `Quick,
      test_remote_fact_is_the_covering_fact,
    ),
    test_case(
      "an obligation's goal is as written",
      `Quick,
      test_goal_is_as_written,
    ),
  ],
);
