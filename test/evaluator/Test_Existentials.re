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

let six = {|theorem six = exists (k : Int) -> 6 == k proof witness 6 => rewrite refl end in |};

let test_obtain_uses_the_fact = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall (n : Int) -> (exists (k : Int) -> n == k) ==> exists (j : Int) -> n == j proof assume h = exists (k : Int) -> n == k => obtain k with hk = h => witness k => at n do rewrite hk end end; rewrite refl end in t|},
    );
  check_proven("the theorem is proven", pm, proof);
};

let test_obtain_cites_a_theorem = () => {
  let (pm, proof) =
    run_named(
      "t",
      six
      ++ {|theorem t = exists (j : Int) -> 6 == j proof obtain k with hk = six => witness k => at 6 do rewrite hk end end; rewrite refl end in t|},
    );
  check_proven("the theorem is proven", pm, proof);
};

let test_obtain_variable_in_goal_is_marked = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall (k : Int) -> (exists (j : Int) -> k == 2 * j) ==> k == k proof assume e = exists (j : Int) -> k == 2 * j => obtain k with hk = e => rewrite refl end in t|},
    );
  marked(pm, proof, BinderCaptures({var: "k"}));
};

let test_obtain_variable_in_fact_is_marked = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall (n : Int) -> (exists (k : Int) -> n < k) ==> 0 == 0 proof assume e = exists (k : Int) -> n < k => obtain n with hn = e => rewrite refl end in t|},
    );
  marked(pm, proof, BinderCaptures({var: "n"}));
};

let test_obtain_from_other_fact_is_marked = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall (n : Int) -> n == 1 ==> n == 1 proof assume h = n == 1 => obtain k with hk = h => at n do rewrite h end end in t|},
    );
  marked(pm, proof, ExpectedExistsFact);
};

/* Soundness regressions: each program states something false, or rests
 * on something unproven, and must not come out `Proven`. */

let not_proven = (msg, pm, proof) =>
  switch (ProofMap.full_status_of_proof(pm, proof)) {
  | Proven =>
    Alcotest.fail(msg ++ "\n--- proof dump ---\n" ++ dump(pm, proof))
  | ProvenModulo(_)
  | Incomplete => ()
  };

let marked_named = (name, mark: ProofMark.t, src) => {
  let (pm, proof) = run_named(name, src);
  not_proven("the theorem is not proven", pm, proof);
  Alcotest.check(
    bool,
    ProofMark.show(mark) ++ " is emitted\n" ++ dump(pm, proof),
    true,
    has_mark_kind(pm, proof, m =>
      String.equal(ProofMark.show(m), ProofMark.show(mark))
    ),
  );
};

/* No value of `W` is finite, so `exists (w : W) -> P` is false. */
let void = "type W = +Wrap(W) in ";

let test_equality_compares_exists_domains = () => {
  let eq = (a, b) =>
    Equality.ignoring_ascriptions.exp(
      Test_Evaluator_Prelude.parse_exp(a),
      Test_Evaluator_Prelude.parse_exp(b),
    );
  let modulo = (a, b) =>
    MatchExp.equal_modulo(
      ~defs=Environment.empty,
      Test_Evaluator_Prelude.parse_exp(a),
      Test_Evaluator_Prelude.parse_exp(b),
    );
  let int = "exists (x : Int) -> x == x";
  let over_bool = "exists (x : Bool) -> x == x";
  Alcotest.check(
    Alcotest.bool,
    "Int and Bool domains differ",
    false,
    eq(int, over_bool),
  );
  Alcotest.check(
    Alcotest.bool,
    "Int and Bool domains differ modulo definitions",
    false,
    modulo(int, over_bool),
  );
  Alcotest.check(
    Alcotest.bool,
    "a written domain differs from none",
    false,
    eq(int, "exists x -> x == x"),
  );
  Alcotest.check(
    Alcotest.bool,
    "the same domain, renamed, is equal",
    true,
    eq(int, "exists (y : Int) -> y == y"),
  );
};

let test_refl_on_different_domains_does_not_prove = () => {
  let (pm, proof) =
    run_named(
      "bad",
      void
      ++ {|theorem bad = (exists (w : W) -> true) == (exists (b : Bool) -> true) proof rewrite refl end in bad|},
    );
  not_proven("refl doesn't equate exists over W and over Bool", pm, proof);
};

let test_refl_on_same_domain_proves = () => {
  let (pm, proof) =
    run(
      {|theorem t = (exists (b : Bool) -> true) == (exists (c : Bool) -> true) proof rewrite refl end in t|},
    );
  check_proven("the same domain, renamed, is refl", pm, proof);
};

let test_fold_avoids_exists_binder = () => {
  let value =
    switch (
      Test_Evaluator_Prelude.parse_exp("fun (x : Int) -> x + 1")
      |> Exp.term_of
    ) {
    | Fun(p, body, t, _) => Exp.fresh(Fun(p, body, t, Some("f")))
    | _ => Alcotest.fail("expected a lambda")
    };
  let env = Environment.of_bindings([("f", value)]);
  let goal =
    Substitution.in_exp(
      Environment.of_bindings([("g", value)]),
      Test_Evaluator_Prelude.parse_exp(
        "exists (f : Int -> Int) -> f(1) == 5 && g(1) == 5",
      ),
    );
  let folded = Definitions.fold(env, goal);
  let printed = print_exp(folded);
  Alcotest.check(
    Alcotest.bool,
    "the binder `f` doesn't capture the folded definition: " ++ printed,
    false,
    contains(printed, "f(1) == 5 && f(1) == 5"),
  );
  let outside =
    Definitions.fold(
      env,
      Substitution.in_exp(
        Environment.of_bindings([("g", value)]),
        Test_Evaluator_Prelude.parse_exp(
          "(exists (h : Int -> Int) -> h(1) == 5) && g(1) == 5",
        ),
      ),
    );
  Alcotest.check(
    Alcotest.bool,
    "outside the binder the definition is named: " ++ print_exp(outside),
    true,
    contains(print_exp(outside), "f(1) == 5"),
  );
};

/* `len([1])` is 1, so the statement is false whatever `len` the binder
 * stands for. Were the step's value of the program's `len` to name its
 * recursive call `len` under the binder, the call would be captured, and
 * `witness` would choose what it returns. */
let test_step_does_not_capture_under_exists = () => {
  let (pm, proof) =
    run_named(
      "bad",
      {|let len = fun xs -> case xs | [] => 0 | x :: t => 1 + len(t) end in theorem bad = (fun (z : [Int] -> Int) -> exists (len : [Int] -> Int) -> z([1]) == 5)(len) proof step; witness fun (l : [Int]) -> 4 => ? in bad|},
    );
  let d = dump(pm, proof);
  Alcotest.check(
    Alcotest.bool,
    "the witness doesn't reach into `len`'s body\n" ++ d,
    false,
    contains(d, "1 + (fun (l"),
  );
  not_proven("the statement is false", pm, proof);
};

let unfinished = "theorem ex = exists (k : Int) -> 0 == 1 proof ? in ";

let test_obtain_from_unfinished_theorem_rests_on_it = () => {
  let (pm, proof) =
    run_named(
      "bad",
      unfinished
      ++ {|theorem bad = 0 == 1 proof obtain k with hk = ex => at 0 do rewrite hk end end; rewrite refl end in bad|},
    );
  not_proven("an unfinished theorem proves nothing outright", pm, proof);
  Alcotest.check(
    Alcotest.bool,
    "citing it is a pending obligation\n" ++ dump(pm, proof),
    true,
    List.exists(
      ProofMap.pending_obligations(pm, proof), ~f=(ob: Obligation.t) =>
      Poly.equal(ob.kind, Obligation.Citation)
    ),
  );
};

let test_obtain_from_unfinished_theorem_written_out = () => {
  let (pm, proof) =
    run_named(
      "bad",
      unfinished
      ++ {|theorem bad = 0 == 1 proof obtain j with hj = (exists (k : Int) -> 0 == 1) => at 0 do rewrite hj end end; rewrite refl end in bad|},
    );
  not_proven(
    "an unfinished theorem's statement written out proves nothing outright",
    pm,
    proof,
  );
};

let test_obtain_written_out_other_domain_is_marked = () =>
  marked_named(
    "bad",
    UnknownFactReverted,
    void
    ++ {|theorem bad = (exists (b : Bool) -> true) ==> false proof assume h = exists (b : Bool) -> true => obtain w with hw = (exists (w : W) -> true) => induction w | Wrap(v) => rewrite ih_v end end in bad|},
  );

let test_obtain_written_out_domain_of_unwritten_binder_is_marked = () =>
  marked_named(
    "bad",
    UnknownFactReverted,
    void
    ++ {|theorem bad = (exists b -> b == true) ==> false proof assume h = exists b -> b == true => obtain w with hw = (exists (w : W) -> w == true) => induction w | Wrap(v) => rewrite ih_v end end in bad|},
  );

let test_obtain_written_out_same_domain = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall (n : Int) -> (exists (k : Int) -> n == k) ==> exists (j : Int) -> n == j proof assume h = exists (k : Int) -> n == k => obtain k with hk = (exists (m : Int) -> n == m) => witness k => at n do rewrite hk end end; rewrite refl end in t|},
    );
  check_proven("the fact written out over its own domain", pm, proof);
};

let test_obtain_alias_domain = () => {
  let (pm, proof) =
    run(
      {|type N = Int in theorem t = forall (n : N) -> (exists (k : N) -> n == k) ==> exists (j : N) -> n == j proof assume h = exists (k : N) -> n == k => obtain (k : N) with hk = h => witness k => at n do rewrite hk end end; rewrite refl end in t|},
    );
  check_proven("a domain written with an alias", pm, proof);
};

let nested = {|theorem bad = (exists (a : Bool) -> exists (b : Bool) -> true) ==> false proof assume h = exists (a : Bool) -> exists (b : Bool) -> true => obtain a with ha = h => |};

let test_nested_obtain_written_type_is_marked = () =>
  marked_named(
    "bad",
    ObtainTypeMismatch({var: "w"}),
    void
    ++ nested
    ++ {|obtain (w : W) with hw = ha => induction w | Wrap(v) => rewrite ih_v end end in bad|},
  );

let test_obtain_written_type_is_marked = () =>
  marked_named(
    "bad",
    ObtainTypeMismatch({var: "w"}),
    void
    ++ {|theorem bad = (exists (b : Bool) -> true) ==> false proof assume h = exists (b : Bool) -> true => obtain (w : W) with hw = h => induction w | Wrap(v) => rewrite ih_v end end in bad|},
  );

let test_obtain_written_type_needs_a_written_domain = () =>
  marked_named(
    "bad",
    ObtainTypeMismatch({var: "w"}),
    void
    ++ {|theorem bad = (exists b -> b == true) ==> false proof assume h = exists b -> b == true => obtain (w : W) with hw = h => induction w | Wrap(v) => rewrite ih_v end end in bad|},
  );

let test_obtain_written_type_matching = () => {
  let (pm, proof) =
    run(
      {|theorem t = forall (n : Int) -> (exists (k : Int) -> n == k) ==> exists (j : Int) -> n == j proof assume h = exists (k : Int) -> n == k => obtain (k : Int) with hk = h => witness k => at n do rewrite hk end end; rewrite refl end in t|},
    );
  check_proven("the witness written at the fact's type", pm, proof);
};

let test_nested_obtain_statics_types_witness_by_fact = () => {
  let marks = src => {
    let (_, statics, _) =
      Test_Evaluator_Prelude.parse_exp(src) |> eval_with_proof;
    Id.Map.fold(statics, ~init=0, ~f=(~key as _, ~data as info, acc) =>
      List.length(Info.marks_of(info)) + acc
    );
  };
  let at = ty =>
    marks(
      void ++ nested ++ "obtain (w : " ++ ty ++ ") with hw = ha => ? in bad",
    );
  Alcotest.check(
    Alcotest.bool,
    "the statics refuse the witness at a type other than the fact's",
    true,
    at("W") > at("Bool"),
  );
};

let test_nested_obtain_rebinding_a_witness_is_marked = () =>
  marked_named(
    "bad",
    ObtainRebinds({var: "k"}),
    {|theorem bad = (exists (a : Int) -> a == 0) ==> (exists (b : Bool) -> b == true) ==> false proof assume h1 = exists (a : Int) -> a == 0 => assume h2 = exists (b : Bool) -> b == true => obtain k with hk = h1 => obtain k with hk2 = h2 => ? in bad|},
  );

let test_obtain_rebinding_a_quantified_variable_is_marked = () =>
  marked_named(
    "bad",
    ObtainRebinds({var: "n"}),
    {|theorem bad = forall (n : Int) -> (exists (b : Bool) -> b == true) ==> 0 == 0 proof assume h = exists (b : Bool) -> b == true => obtain n with hn = h => rewrite refl end in bad|},
  );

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
    test_case(
      "obtain: the body uses the fact",
      `Quick,
      test_obtain_uses_the_fact,
    ),
    test_case(
      "obtain: from a cited theorem",
      `Quick,
      test_obtain_cites_a_theorem,
    ),
    test_case(
      "obtain: a variable already in the goal is marked",
      `Quick,
      test_obtain_variable_in_goal_is_marked,
    ),
    test_case(
      "obtain: a variable already in the fact is marked",
      `Quick,
      test_obtain_variable_in_fact_is_marked,
    ),
    test_case(
      "obtain: a fact that isn't an exists is marked",
      `Quick,
      test_obtain_from_other_fact_is_marked,
    ),
    test_case(
      "soundness: equality compares quantifier domains",
      `Quick,
      test_equality_compares_exists_domains,
    ),
    test_case(
      "soundness: refl doesn't equate exists over different domains",
      `Quick,
      test_refl_on_different_domains_does_not_prove,
    ),
    test_case(
      "refl equates exists over the same domain",
      `Quick,
      test_refl_on_same_domain_proves,
    ),
    test_case(
      "soundness: folding a definition avoids an exists binder",
      `Quick,
      test_fold_avoids_exists_binder,
    ),
    test_case(
      "soundness: a step doesn't capture under an exists binder",
      `Quick,
      test_step_does_not_capture_under_exists,
    ),
    test_case(
      "soundness: obtain from an unfinished theorem rests on it",
      `Quick,
      test_obtain_from_unfinished_theorem_rests_on_it,
    ),
    test_case(
      "soundness: obtain from an unfinished theorem written out",
      `Quick,
      test_obtain_from_unfinished_theorem_written_out,
    ),
    test_case(
      "soundness: obtain from a fact written out over another domain",
      `Quick,
      test_obtain_written_out_other_domain_is_marked,
    ),
    test_case(
      "soundness: obtain writing a domain the fact doesn't",
      `Quick,
      test_obtain_written_out_domain_of_unwritten_binder_is_marked,
    ),
    test_case(
      "obtain: a fact written out over its own domain",
      `Quick,
      test_obtain_written_out_same_domain,
    ),
    test_case(
      "soundness: nested obtain with a witness written at another type",
      `Quick,
      test_nested_obtain_written_type_is_marked,
    ),
    test_case(
      "soundness: obtain with a witness written at another type",
      `Quick,
      test_obtain_written_type_is_marked,
    ),
    test_case(
      "soundness: obtain with a witness type the fact doesn't write",
      `Quick,
      test_obtain_written_type_needs_a_written_domain,
    ),
    test_case(
      "obtain: a witness written at the fact's type",
      `Quick,
      test_obtain_written_type_matching,
    ),
    test_case(
      "obtain: a domain written with an alias",
      `Quick,
      test_obtain_alias_domain,
    ),
    test_case(
      "soundness: statics type a nested obtain's witness by the fact",
      `Quick,
      test_nested_obtain_statics_types_witness_by_fact,
    ),
    test_case(
      "soundness: nested obtain can't rebind a witness",
      `Quick,
      test_nested_obtain_rebinding_a_witness_is_marked,
    ),
    test_case(
      "soundness: obtain can't rebind a quantified variable",
      `Quick,
      test_obtain_rebinding_a_quantified_variable_is_marked,
    ),
  ],
);
