open Language;
open Test_ProofMap.Harness;

/* No function extensionality, and β at any argument. A `fun`'s
 * parameter can then receive a diverging argument, so rewriting under
 * the lambda may not treat it as a value: otherwise `0 == -1` is
 * provable. Function facts are stated pointwise instead. */

let status_of = (name, src): string => {
  let (pm, proof) = run_named(name, src);
  switch (ProofMap.full_status_of_proof(pm, proof)) {
  | Proven => "Proven"
  | ProvenModulo(_) => "ProvenModulo"
  | Refuted => "Refuted"
  | Incomplete => "Incomplete"
  };
};

let check_status = (~theorem="t", expected, src) => {
  let (pm, proof) = run_named(theorem, src);
  Alcotest.check(
    Alcotest.string,
    "status\n" ++ dump(pm, proof),
    expected,
    status_of(theorem, src),
  );
};

/* A step that needs a term standard isn't refused: it leaves `!!e`
 * pending, and the theorem then rests on it (`ProvenModulo`). */
let check_not_proven = (~theorem="t", src) => {
  let (pm, proof) = run_named(theorem, src);
  let status = status_of(theorem, src);
  Alcotest.check(
    Alcotest.bool,
    "not proven, got " ++ status ++ "\n" ++ dump(pm, proof),
    false,
    String.equal(status, "Proven"),
  );
};

let loop = "let loop = fun (x: Int) -> loop(x) + 1 in ";

let lists = {|let len = fun (xs: [Int]) -> case xs | [] => 0 | _ :: t => 1 + len(t) end in
let app = fun (xs: [Int], ys: [Int]) -> case xs | [] => ys | x :: t => x :: app(t, ys) end in
|};

let crops = {|type Crop = + Seed + Sprout + Bloom in
let grow = fun (c: Crop) -> case c | Seed => Sprout | Sprout => Bloom | Bloom => Bloom end in
let size = fun (cs: [Crop]) -> case cs | [] => 0 | _ :: t => 1 + size(t) end in
|};

let tests = (
  "FullBeta",
  [
    Alcotest.test_case(
      "0 == -1 by rewriting under a lambda applied to a loop is refused",
      `Quick,
      () =>
      check_not_proven(
        loop
        ++ {|theorem t = 0 == -1 proof
  have m = (0 == -1) == ((fun (x: Int) -> x - x)(loop(0)) == (fun (x: Int) -> x - (x + 1))(loop(0))) proof
    at x - x do algebra 0 end end;
    at x - (x + 1) do algebra -1 end end;
    at (fun (x: Int) -> 0)(loop(0)) do step end;
    at (fun (x: Int) -> -1)(loop(0)) do step end;
    rewrite refl end
  =>
  rewrite m end;
  at (fun (x: Int) -> x - x)(loop(0)) do step end;
  at (fun (x: Int) -> x - (x + 1))(loop(0)) do step end;
  at loop(0) index 1 do step end;
  rewrite refl end
in t|},
      )
    ),
    /* The half of the route above that doesn't rest on `refl` at a
     * diverging term, which the 30 Nov decision ungates: two functions
     * made equal by algebra on their bodies, then applied to `loop(0)`. */
    Alcotest.test_case(
      "functions equal by algebra under the lambda, applied to a loop",
      `Quick,
      () =>
      check_not_proven(
        loop
        ++ {|theorem t = (0 == -1) == ((fun (x: Int) -> x - x)(loop(0)) == (fun (x: Int) -> x - (x + 1))(loop(0))) proof
  at x - x do algebra 0 end end;
  at x - (x + 1) do algebra -1 end end;
  at (fun (x: Int) -> 0)(loop(0)) do step end;
  at (fun (x: Int) -> -1)(loop(0)) do step end;
  rewrite refl end
in t|},
      )
    ),
    Alcotest.test_case("algebra under a lambda is refused", `Quick, () =>
      check_not_proven(
        {|theorem t = (fun (x: Int) -> x - x) == (fun (x: Int) -> 0) proof
  at x - x do algebra 0 end end; rewrite refl end
in t|},
      )
    ),
    Alcotest.test_case(
      "a split on a lambda's parameter under the lambda is refused", `Quick, () =>
      check_not_proven(
        {|theorem t = (fun (b: Bool) -> b || !b) == (fun (b: Bool) -> true) proof
  at b || !b do cases b | true => step | false => step end end; rewrite refl end
in t|},
      )
    ),
    Alcotest.test_case(
      "a call with a tuple parameter steps at an argument with no value",
      `Quick,
      () =>
      check_status(
        "Proven",
        loop
        ++ {|let first = fun (a, b) -> a in
theorem t = first(1, loop(0)) == 1 proof
  at first(1, loop(0)) do step end; rewrite refl end
in t|},
      )
    ),
    Alcotest.test_case(
      "a step chooses the arms of a case on each parameter in turn", `Quick, () =>
      check_status(
        "Proven",
        loop
        ++ {|let second = fun (u, v) -> case u | [] => 0 | _ :: _ => case v | [] => 0 | y :: _ => y end end in
theorem t = second([1], [loop(0)]) == loop(0) proof
  at second([1], [loop(0)]) do step end; rewrite refl end
in t|},
      )
    ),
    Alcotest.test_case(
      "algebra under a forall in the goal still works", `Quick, () =>
      check_status(
        "Proven",
        {|theorem t = forall x: Int -> x - x == 0 proof
  at x - x do algebra 0 end end; rewrite refl end
in t|},
      )
    ),
    Alcotest.test_case(
      "the pointwise statement of a function fact is provable", `Quick, () =>
      check_status(
        "Proven",
        {|let f = fun (x: Int) -> x - x in
theorem t = forall x: Int -> f(x) == 0 proof
  at f(x) do step end; at x - x do algebra 0 end end; rewrite refl end
in t|},
      )
    ),
    Alcotest.test_case(
      "a recursive function unfolds at an unfinished argument", `Quick, () =>
      check_status(
        "Proven",
        lists
        ++ {|theorem t = forall x: Int -> forall xs: [Int] -> forall ys: [Int] -> len(x :: app(xs, ys)) == 1 + len(app(xs, ys)) proof
  at len(x :: app(xs, ys)) do step end; rewrite refl end
in t|},
      )
    ),
    Alcotest.test_case(
      "a call in a list's head does not block the list's function", `Quick, () =>
      check_status(
        "Proven",
        crops
        ++ {|theorem t = size(grow(Sprout) :: []) == 1 + size([]) proof
  at size(grow(Sprout) :: []) do step end; rewrite refl end
in t|},
      )
    ),
    Alcotest.test_case(
      "no arm is chosen when an earlier pattern needs an unfinished part",
      `Quick,
      () =>
      check_not_proven(
        lists
        ++ {|let empty = fun (l: [Int]) -> case l | [] => true | _ => false end in
theorem t = forall xs: [Int] -> forall ys: [Int] -> empty(app(xs, ys)) == false proof
  at empty(app(xs, ys)) do step end; rewrite refl end
in t|},
      )
    ),
    /* No inversion: β makes `(fun z -> 0)(loop(0))` provably `0`, but
     * that says nothing about `loop(0)`, which a lemma still can't be
     * instantiated at. */
    Alcotest.test_case(
      "a lemma can't be instantiated at a loop that β discarded", `Quick, () =>
      check_not_proven(
        loop
        ++ {|theorem lem = forall n: Int -> n - n == 0 proof
  at n - n do algebra 0 end end; rewrite refl end
in
theorem t = (fun (z: Int) -> 0)(loop(0)) == loop(0) - loop(0) proof
  at (fun (z: Int) -> 0)(loop(0)) do step end;
  at loop(0) - loop(0) do rewrite lem end end;
  rewrite refl end
in t|},
      )
    ),
    /* An open argument substituted under a binder of the same name is
     * not captured: the inner `y` is renamed. */
    Alcotest.test_case("β with an open argument doesn't capture", `Quick, () =>
      check_status(
        "Proven",
        {|theorem t = forall y: Int -> (fun (x: Int) -> fun (y: Int) -> x + y)(y + 1)(2) == (y + 1) + 2 proof
  at (fun (x: Int) -> fun (y: Int) -> x + y)(y + 1) do step end;
  at $e(2) do step end;
  rewrite refl end
in t|},
      )
    ),
  ],
);
