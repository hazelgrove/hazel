open Language;
open Test_ProofMap.Harness;

/* `evaluate`: `step`s anywhere in the goal until none applies. */

let check_status = (~theorem="t", expected, src) => {
  let (pm, proof) = run_named(theorem, src);
  Alcotest.check(
    Alcotest.string,
    "status\n" ++ dump(pm, proof),
    expected,
    status_of(theorem, src),
  );
};

let refused = src => {
  let (pm, proof) = run_named("t", src);
  Alcotest.check(
    Alcotest.bool,
    "NothingToStep\n" ++ dump(pm, proof),
    true,
    has_mark_kind(
      pm,
      proof,
      fun
      | ProofMark.NothingToStep => true
      | _ => false,
    ),
  );
};

let tests = (
  "EvaluateStep",
  [
    Alcotest.test_case("a closed goal evaluates to true", `Quick, () =>
      check_status(
        "Proven",
        "let double = fun n -> n + n in theorem t = double(2) + 1 == 5 proof evaluate in t",
      )
    ),
    Alcotest.test_case("recursive calls are run", `Quick, () =>
      check_status(
        "Proven",
        "let len = fun xs -> case xs | [] => 0 | _ :: t => 1 + len(t) end in theorem t = len([1, 2, 3]) == 3 proof evaluate in t",
      )
    ),
    Alcotest.test_case("a focused part evaluates in place", `Quick, () =>
      check_status(
        "Proven",
        "let double = fun n -> n + n in theorem t = forall x: Int -> x + double(2) == x + 4 proof at double(2) do evaluate end; rewrite refl end in t",
      )
    ),
    Alcotest.test_case("a goal that can't step is refused", `Quick, () =>
      refused("theorem t = forall x: Int -> x == x proof evaluate in t")
    ),
  ],
);
