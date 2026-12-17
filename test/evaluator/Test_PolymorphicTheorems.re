open Alcotest;
open Language;
open Test_Evaluator_Prelude;
open Test_ProofMap.Harness;

let first_pair = {|let first = fun (p, q) -> p in
theorem first_pair = typfun A -> typfun B -> forall x: A -> forall y: B -> first((x, y)) == x proof
  at first((x, y)) do step end; rewrite refl end
in
|};

let check_proven = (name: string, src: string) => {
  let (statics, _) = statics_and_elab(parse_exp(src));
  check(
    list(string),
    "no static errors",
    [],
    Haz3lcore.ErrorPrint.all(statics),
  );
  let (pm, proof) = run_named(name, src);
  switch (ProofMap.full_status_of_proof(pm, proof)) {
  | Proven => ()
  | ProvenModulo(_)
  | Incomplete => fail("not proven")
  };
};

let tests = (
  "Evaluator.PolymorphicTheorems",
  [
    test_case(
      "a theorem under typfun is proved at an arbitrary type", `Quick, () =>
      check_proven("first_pair", first_pair ++ "0")
    ),
    test_case(
      "a polymorphic theorem rewrites at a particular type", `Quick, () =>
      check_proven(
        "t",
        first_pair
        ++ "theorem t = forall n: Int -> first((n, true)) + 1 == n + 1 proof at first((n, true)) do rewrite first_pair end end; rewrite refl end in 0",
      )
    ),
    test_case("a polymorphic theorem reverts at a particular type", `Quick, () =>
      check_proven(
        "t",
        first_pair
        ++ "theorem first_self = typfun A -> forall x: A -> first((x, x)) == x proof at first((x, x)) do rewrite first_pair end end; rewrite refl end in "
        ++ "theorem t = forall n: Int -> first((n, n)) == n proof revert first_self with x = n => assume h = first((n, n)) == n => at first((n, n)) do rewrite h end end; rewrite refl end in 0",
      )
    ),
  ],
);
