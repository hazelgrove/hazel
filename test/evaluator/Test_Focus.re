open Alcotest;
open Language;
open Test_ProofMap.Harness;

/* `from <selector> at <n> do <steps> end`: the steps act on one
 * occurrence of the selector, and their result is put back in the goal.
 * The rewrite steps themselves act only at the root of their goal. */

let outgoing = (pm: ProofMap.t, p: Proof.t): string =>
  switch (ProofMap.lookup(Proof.rep_id(p), pm)) {
  | Some({outgoing: Some(e), _}) => print_exp(e)
  | _ => Alcotest.fail("no outgoing goal recorded\n" ++ dump(pm, p))
  };

/* The first step of a chain. */
let head = (p: Proof.t): Proof.t =>
  switch (p.term) {
  | Seq(first, _) => first
  | _ => p
  };

let focus_body = (p: Proof.t): Proof.t =>
  switch (p.term) {
  | Focus({body, _}) => body
  | _ => Alcotest.fail("not a focus: " ++ Proof.show(p))
  };

let has = (pred, pm, proof) => has_mark_kind(pm, proof, pred);

let nothing_to_step: ProofMark.t => bool =
  fun
  | NothingToStep => true
  | _ => false;

let test_at_selects_the_nth_match = () => {
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = (1 + 1) * (1 + 1) == 4 proof from 1 + 1 at 2 do step end; ? in t",
    );
  check(
    string,
    "the second `1 + 1` is evaluated in place",
    "(1 + 1) * 2 == 4",
    outgoing(pm, head(proof)),
  );
};

let test_missing_occurrence_is_marked = () => {
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = (1 + 1) * (1 + 1) == 4 proof from 1 + 1 at 3 do step end in t",
    );
  check(
    bool,
    "there is no third `1 + 1`",
    true,
    has(
      fun
      | PatternNotFound({ordinal: 3, _}) => true
      | _ => false,
      pm,
      proof,
    ),
  );
};

let test_steps_chain_inside_a_focus = () => {
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = (2 + 3) * 2 == 10 proof from (2 + 3) * 2 do from 2 + 3 do step end; step end; step in t",
    );
  check_mark_free("a focus of two steps", pm, proof);
  check_proven("its result is lifted into the goal", pm, proof);
};

let test_eval_refuses_a_root_that_is_not_a_redex = () => {
  let (pm, proof) = run_named("t", "theorem t = 1 + 2 == 3 proof step in t");
  check(
    bool,
    "`1 + 2 == 3` can't step at its root",
    true,
    has(nothing_to_step, pm, proof),
  );
};

let test_obligations_belong_to_the_inner_step = () => {
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = forall y: Int -> forall z: Int -> (y / z > 0 || true) == true proof from y / z > 0 || true do rewrite or_true end end; ? in t",
    );
  let focus = head(proof);
  let obligations = p =>
    switch (ProofMap.lookup(Proof.rep_id(p), pm)) {
    | Some(entry) => List.length(entry.obligations)
    | None => Alcotest.fail("no entry")
    };
  check(int, "the focus incurs none", 0, obligations(focus));
  check(
    bool,
    "the rewrite incurs the divisor's",
    true,
    obligations(focus_body(focus)) > 0,
  );
};

/* Under a binder the variable is fresh: closed parts still evaluate, an
 * open part can't, and an outer fact about a same-named variable isn't
 * available. */
let test_eval_under_a_binder = () => {
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = (fun x: Int -> 1 + 2) == (fun x: Int -> 3) proof from 1 + 2 do step end; rewrite refl end in t",
    );
  check_mark_free("a closed subterm of a lambda body steps", pm, proof);
  check_proven("and the lambdas are then equal", pm, proof);
};

let test_open_term_does_not_step = () => {
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = (fun x: Int -> x + 0) == (fun x: Int -> x) proof from x + 0 do step end in t",
    );
  check(
    bool,
    "`x + 0` with `x` bound by the lambda can't step",
    true,
    has(nothing_to_step, pm, proof),
  );
};

/* Anything but a positive literal after `at` makes the focus a hole. */
let test_occurrence_is_a_positive_literal = () =>
  List.iter(
    ~f=
      at => {
        let (_, proof) =
          run_named(
            "t",
            "theorem t = 1 + 1 == 2 proof from 1 + 1 at "
            ++ at
            ++ " do step end in t",
          );
        check(
          bool,
          "`at " ++ at ++ "` is not a focus",
          false,
          switch (proof.term) {
          | Focus(_) => true
          | _ => false
          },
        );
      },
    ["0", "x", "?"],
  );

/* A selector that is just a definition's name finds it in the goal. */
let test_selector_naming_a_definition = () => {
  let (pm, proof) =
    run_named(
      "t",
      "let rev = fun xs -> case xs | [] => [] | x :: t => rev(t) @ [x] end in theorem t = rev([]) == [] proof from rev do step end; ? in t",
    );
  check(
    bool,
    "found\n" ++ dump(pm, proof),
    false,
    has(
      fun
      | ProofMark.PatternNotFound(_) => true
      | _ => false,
      pm,
      proof,
    ),
  );
};

/* `step` on a focused redex contracts it whatever its argument is. */
let first_outgoing = (src: string): string => {
  let (pm, proof) = run_named("t", src);
  outgoing(pm, head(proof));
};

let refused = (src: string): bool => {
  let (pm, proof) = run_named("t", src);
  has(nothing_to_step, pm, proof);
};

let test_redexes_contract_at_any_argument = () => {
  check(
    string,
    "a lambda applied to a sum",
    "2 + 3 + 1 == 6",
    first_outgoing(
      "theorem t = (fun x -> x + 1)(2 + 3) == 6 proof from (fun x -> x + 1)(2 + 3) do step end; ? in t",
    ),
  );
  check(
    string,
    "a let",
    "2 + 3 + 1 == 6",
    first_outgoing(
      "theorem t = (let x = 2 + 3 in x + 1) == 6 proof from (let x = 2 + 3 in x + 1) do step end; ? in t",
    ),
  );
  check(
    string,
    "a named function",
    "2 + 3 + 1 == 6",
    first_outgoing(
      "let inc = fun x -> x + 1 in theorem t = inc(2 + 3) == 6 proof from inc(2 + 3) do step end; ? in t",
    ),
  );
  check(
    string,
    "a value argument",
    "5 + 1 == 6",
    first_outgoing(
      "theorem t = (fun x -> x + 1)(5) == 6 proof from (fun x -> x + 1)(5) do step end; ? in t",
    ),
  );
};

let test_some_redexes_wait_for_a_value = () => {
  check(
    bool,
    "a destructuring parameter needs its argument's shape",
    true,
    refused(
      "theorem t = (fun (a, b) -> a + b)(if true then (1, 2) else (3, 4)) == 3 proof from (fun (a, b) -> a + b)(if true then (1, 2) else (3, 4)) do step end; ? in t",
    ),
  );
  check(
    bool,
    "a recursive function unfolds at any argument (full β)",
    false,
    refused(
      "let count = fun n -> if n <= 0 then 0 else count(n - 1) in theorem t = count(1 + 1) == 0 proof from count(1 + 1) do step end; ? in t",
    ),
  );
  check(
    bool,
    "a root that isn't a redex, with an operand that isn't a value",
    true,
    refused("theorem t = 2 + 3 == 5 proof step; ? in t"),
  );
};

/* A goal's variables are free, so the argument's must not be captured
 * by a binder in the body. */
let test_contraction_avoids_capture = () => {
  check(
    string,
    "a variable argument",
    "(fun y' -> y) == (fun z -> y)",
    first_outgoing(
      "theorem t = forall y: Int -> (fun x -> fun y -> x)(y) == (fun z -> y) proof from (fun x -> fun y -> x)(y) do step end; ? in t",
    ),
  );
  check(
    string,
    "an argument that isn't a value",
    "(fun y' -> y + (1 + 1)) == (fun z -> y)",
    first_outgoing(
      "theorem t = forall y: Int -> (fun x -> fun y -> x)(y + (1 + 1)) == (fun z -> y) proof from (fun x -> fun y -> x)(y + (1 + 1)) do step end; ? in t",
    ),
  );
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = forall y: Int -> (fun x -> fun y -> x)(y)(0) == 0 proof from (fun x -> fun y -> x)(y) do step end; step; ? in t",
    );
  check(
    bool,
    "so a false statement isn't proved",
    false,
    Poly.equal(ProofMap.full_status_of_proof(pm, proof), ProofMap.Proven),
  );
};

/* The argument has no value, but beta at any argument doesn't ask for
 * one, so this is provable. */
let test_contraction_drops_an_argument_with_no_value = () => {
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = (fun x -> 0)(1 / 0) == 0 proof from (fun x -> 0)(1 / 0) do step end; step in t",
    );
  check(
    bool,
    "proven",
    true,
    Poly.equal(ProofMap.full_status_of_proof(pm, proof), ProofMap.Proven),
  );
};

/* A focus on one side of a connective gets the other side as `given`
 * (`ProofCheck.Given`). */

let proven = (pm, proof) =>
  Poly.equal(ProofMap.full_status_of_proof(pm, proof), ProofMap.Proven);

/* Substituting one equation of a system into another. `x` is a
 * quantified variable, so `x == 3` is standard outright and `given` is
 * the equation itself: no conditions. */
let test_given_substitutes_an_equation = () => {
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = forall x: Int -> forall y: Int -> (x == 3 && y == x + 1) == (x == 3 && y == 4) proof from x + 1 do from x do rewrite given end end; step end; rewrite refl end in t",
    );
  check_mark_free("rewriting with `given`", pm, proof);
  check_proven("with nothing left over", pm, proof);
};

/* A conjunction beside the focus gives a fact per conjunct, however the
 * system is bracketed. */
let test_given_splits_a_conjunction = () => {
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = forall x: Int -> forall y: Int -> forall z: Int -> ((x == 3 && y == 4) && z == x + y) == ((x == 3 && y == 4) && z == 7) proof from x + y do from x do rewrite given1 end end; from y do rewrite given2 end end; step end; rewrite refl end in t",
    );
  check_mark_free("`given1` and `given2`", pm, proof);
  check_proven("with nothing left over", pm, proof);
};

/* Unguarded, `given` would prove `true == false`: assuming the
 * self-negating `p(0)` turns `true` into `false`, so `p(0) && true`
 * would equal `p(0) && false`, and `and_true` and `and_false` make that
 * `p(0) == false`. Guarded, each use leaves `!!p(0)`, which nothing
 * discharges. Likewise with `p(0)` on the right. */
let test_given_is_guarded = () => {
  let attack = (statement, selector) => {
    let (pm, proof) =
      run_named(
        "t",
        "let p = fun (n: Int) -> !p(n) in theorem t = "
        ++ statement
        ++ " proof from "
        ++ selector
        ++ " do rewriteleft given end; step; from p(0) do rewrite given end end; step end; rewrite refl end in t",
      );
    check(
      bool,
      statement ++ " is not proved\n" ++ dump(pm, proof),
      false,
      proven(pm, proof),
    );
    check(
      bool,
      statement ++ ": each use of `given` leaves `!!p(0)`",
      true,
      List.length(
        without_citations(ProofMap.obligations_of_proof(pm, proof)),
      )
      > 0,
    );
  };
  attack("(p(0) && true) == (p(0) && false)", "true");
  attack("(true && p(0)) == (false && p(0))", "true");
};

/* An `if`'s branches get its condition with no guard: both sides of the
 * rewrite take the same branch. */
let test_if_branch_is_unguarded = () => {
  let (pm, proof) =
    run_named(
      "t",
      "let q = fun (n: Int) -> q(n) in theorem t = (if q(0) then q(0) else false) == (if q(0) then true else false) proof from q(0) at 2 do rewrite given end end; rewrite refl end in t",
    );
  check_mark_free("rewriting with the condition", pm, proof);
  check_proven("with nothing left over", pm, proof);
};

/* A side that mentions a variable bound between it and the focus is
 * about another variable of that name. */
let test_given_skips_a_captured_side = () => {
  let (pm, proof) =
    run_named(
      "t",
      "theorem t = forall x: Int -> (x == 3 && (fun x: Int -> x) == (fun y: Int -> y)) == true proof from x at 2 do rewrite given end end; ? in t",
    );
  check(
    bool,
    "the lambda's `x` gets no `given`\n" ++ dump(pm, proof),
    true,
    has(_ => true, pm, proof),
  );
};

let tests = (
  "Evaluator.Focus",
  [
    test_case(
      "given substitutes an equation of a system",
      `Quick,
      test_given_substitutes_an_equation,
    ),
    test_case(
      "given splits a conjunction",
      `Quick,
      test_given_splits_a_conjunction,
    ),
    test_case(
      "given is guarded, so true == false is not proved",
      `Quick,
      test_given_is_guarded,
    ),
    test_case(
      "an if branch gets its condition unguarded",
      `Quick,
      test_if_branch_is_unguarded,
    ),
    test_case(
      "given skips a side about a captured variable",
      `Quick,
      test_given_skips_a_captured_side,
    ),
    test_case(
      "step contracts a focused redex whatever its argument",
      `Quick,
      test_redexes_contract_at_any_argument,
    ),
    test_case(
      "destructuring, recursion and other roots wait for a value",
      `Quick,
      test_some_redexes_wait_for_a_value,
    ),
    test_case(
      "a contraction avoids capture",
      `Quick,
      test_contraction_avoids_capture,
    ),
    test_case(
      "a contraction can drop an argument with no value",
      `Quick,
      test_contraction_drops_an_argument_with_no_value,
    ),
    test_case(
      "an occurrence is a positive literal",
      `Quick,
      test_occurrence_is_a_positive_literal,
    ),
    test_case(
      "at n selects the nth match",
      `Quick,
      test_at_selects_the_nth_match,
    ),
    test_case(
      "a missing occurrence is marked",
      `Quick,
      test_missing_occurrence_is_marked,
    ),
    test_case(
      "steps chain inside a focus and the result is lifted",
      `Quick,
      test_steps_chain_inside_a_focus,
    ),
    test_case(
      "eval refuses a root that is not a redex",
      `Quick,
      test_eval_refuses_a_root_that_is_not_a_redex,
    ),
    test_case(
      "obligations belong to the inner step",
      `Quick,
      test_obligations_belong_to_the_inner_step,
    ),
    test_case("eval under a binder", `Quick, test_eval_under_a_binder),
    test_case(
      "an open term does not step",
      `Quick,
      test_open_term_does_not_step,
    ),
    test_case(
      "a selector naming a definition finds it",
      `Quick,
      test_selector_naming_a_definition,
    ),
  ],
);
