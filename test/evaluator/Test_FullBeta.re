open Test_ProofMap.Harness;

/* No function extensionality, and β at any argument. Function facts are
 * stated pointwise. */

let check_status = (~theorem="t", expected, src) => {
  let (pm, proof) = run_named(theorem, src);
  Alcotest.check(
    Alcotest.string,
    "status\n" ++ dump(pm, proof),
    expected,
    status_of(theorem, src),
  );
};

let check_not_proven = (~theorem="t", src) => {
  let (pm, proof) = run_named(theorem, src);
  let status = status_of(theorem, src);
  Alcotest.check(
    Alcotest.bool,
    "not proven, got " ++ status ++ "\n" ++ dump(pm, proof),
    true,
    String.equal(status, "Incomplete"),
  );
};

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
    Alcotest.test_case(
      "a call with a tuple parameter steps at an argument with no value",
      `Quick,
      () =>
      check_status(
        "Proven",
        {|let first = fun (a, b) -> a in
theorem t = forall y: Int -> first(1, y + 1) == 1 proof
  at first(1, y + 1) do step end; rewrite refl end
in t|},
      )
    ),
    Alcotest.test_case(
      "a step chooses the arms of a case on each parameter in turn", `Quick, () =>
      check_status(
        "Proven",
        {|let second = fun (u: [Int], v: [Int]) -> case u | [] => 0 | _ :: _ => case v | [] => 0 | y :: _ => y end end in
theorem t = forall z: Int -> second([1], [z + 1]) == z + 1 proof
  at second([1], [z + 1]) do step end; rewrite refl end
in t|},
      )
    ),
  ],
);
