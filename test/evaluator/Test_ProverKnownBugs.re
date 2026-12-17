open Language;
open Test_ProofMap.Harness;

/* Each case pins a bug as it behaves today, named by its id in the
 * prover's bug list. When a fix changes the behaviour the case fails:
 * move its program to the regression tests of the area it belongs to,
 * asserting the right verdict, and mark the bug fixed. */

let pinned = (id, what, ~theorem="bad", ~now, src) =>
  Alcotest.test_case(id ++ ": " ++ what, `Quick, () =>
    Alcotest.check(
      Alcotest.string,
      id ++ " still behaves as filed",
      now,
      status_of(theorem, src),
    )
  );

let parse_exp = Test_Evaluator_Prelude.parse_exp;

let statics_marks = (src): list(Mark.t) => {
  let (_, statics, _) = src |> parse_exp |> eval_with_proof;
  Id.Map.fold(statics, ~init=[], ~f=(~key as _, ~data as info, acc) =>
    Info.marks_of(info) @ acc
  );
};

let tests = ("ProverKnownBugs", []);
