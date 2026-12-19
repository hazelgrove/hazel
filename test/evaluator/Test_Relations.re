open Alcotest;
open Language;
open Test_ProofMap.Harness;
open Poly;

/* `<== <step>`: the step may replace the goal with one that implies it;
 * `==> <step>`, with one it implies. `<= <step>`, `< <step>`,
 * `>= <step>`, `> <step>`: an Int term related to the one the step was
 * given. Each lifts out of a focus by laws. */

let reaches_true = (pm, proof) =>
  ProofMap.status_of_proof(pm, proof) == Some(true);

let implication_facts = {|theorem t = forall b: Bool -> forall c: Bool -> (b ==> c) ==> b ==> c proof assume h = b ==> c => assume hb = b => |};

let test_rewrite_turns_conclusion_into_premise = () => {
  let (pm, proof) =
    run_named(
      "t",
      implication_facts ++ {|<== rewrite h end; rewrite hb end in t|},
    );
  check_mark_free("the proof", pm, proof);
  check(bool, "the goal reaches true", true, reaches_true(pm, proof));
};

let lt_of_le = {|theorem lt_of_le = forall a: Int -> forall b: Int -> a <= b ==> a < b + 1 proof ? in
|};

let test_premise_becomes_the_goal = () => {
  let (pm, proof, obligations) =
    obligations_named(
      "t",
      lt_of_le
      ++ {|theorem t = forall x: Int -> 0 < x * x + 1 proof <== rewrite lt_of_le end in t|},
    );
  check_mark_free("the proof", pm, proof);
  check_exp(
    "the goal after the step",
    "0 <= x * x",
    require_exp(
      "an outgoing goal",
      ProofMap.lookup(Proof.rep_id(proof), pm)
      |> Option.bind(~f=(e: ProofMap.entry) => e.outgoing),
    ),
  );
  check(
    bool,
    "the premise is not a side condition",
    false,
    List.exists(
      ~f=(ob: Obligation.t) => Poly.equal(ob.kind, Obligation.Premise),
      obligations,
    ),
  );
};

/* Without `<==`, the same citation rewrites the conclusion to `true` and
 * leaves the premise as a side condition, as before. */
let test_without_prefix_premise_is_a_condition = () => {
  let (_, _, obligations) =
    obligations_named(
      "t",
      lt_of_le
      ++ {|theorem t = forall x: Int -> 0 < x * x + 1 proof rewrite lt_of_le end in t|},
    );
  check(
    bool,
    "the premise is a side condition",
    true,
    List.exists(
      ~f=(ob: Obligation.t) => Poly.equal(ob.kind, Obligation.Premise),
      obligations,
    ),
  );
};

/* `<== a; b` relates `a` alone. */
let test_prefix_binds_tighter_than_seq = () => {
  let (_, proof) =
    run_named(
      "t",
      implication_facts ++ {|<== rewrite h end; rewrite hb end in t|},
    );
  let rec under_binders = (p: Proof.t) =>
    switch (p.term) {
    | Assume(_, _, body) => under_binders(body)
    | _ => p
    };
  switch (under_binders(proof).term) {
  | Seq({term: Related(ImpliedBy, _), _}, _) => ()
  | _ => Alcotest.fail("expected `(<== a); b`")
  };
};

/* Must not prove: `A ==> B` doesn't turn the goal `A` into `B`. */
let test_converse_is_refused = () => {
  let (pm, proof) =
    run_named(
      "t",
      {|theorem t = forall b: Bool -> forall c: Bool -> (b ==> c) ==> c ==> b proof assume h = b ==> c => assume hc = c => <== rewriteleft h end; rewrite hc end in t|},
    );
  check(
    bool,
    "the step doesn't apply",
    true,
    has_mark_kind(
      pm,
      proof,
      fun
      | ProofMark.RuleDoesNotApply(_) => true
      | _ => false,
    ),
  );
  check(bool, "the goal doesn't reach true", false, reaches_true(pm, proof));
};

let outgoing = (pm, proof) =>
  require_exp(
    "an outgoing goal",
    ProofMap.lookup(Proof.rep_id(proof), pm)
    |> Option.bind(~f=(e: ProofMap.entry) => e.outgoing),
  );

/* `<==` on one side of an `&&` lifts to `<==` on the whole. */
let test_implied_by_lifts_out_of_and = () => {
  let (pm, proof) =
    run_named(
      "t",
      lt_of_le
      ++ {|theorem t = forall x: Int -> (0 < x * x + 1) && true proof at 0 < x * x + 1 do <== rewrite lt_of_le end end in t|},
    );
  check_mark_free("the proof", pm, proof);
  check_exp(
    "the goal after the focus",
    "(0 <= x * x) && true",
    outgoing(pm, proof),
  );
};

/* Must not prove for free: the lemma's instantiation must still be
 * standard. */
let test_instantiation_is_gated = () => {
  let (_, _, obligations) =
    obligations_named(
      "t",
      {|theorem pos_ne = forall x: Int -> x > 0 ==> x != 0 proof ? in
theorem t = 1 / 0 != 0 proof <== rewrite pos_ne end in t|},
    );
  switch (
    List.filter(
      ~f=
        (ob: Obligation.t) =>
          Poly.equal(ob.kind, Obligation.Definedness)
          || Poly.equal(ob.kind, Obligation.Standardness),
      obligations,
    )
  ) {
  | [ob, ..._] =>
    check(bool, "it is pending", true, Obligation.is_pending(ob))
  | [] => Alcotest.fail("expected the instantiation to be gated")
  };
};

module Rows = Web.StepperRows;
module Fixture = Test_StepperView.Fixture;

/* The row below a `<==` step reads `⇐`, written; the chain then aims at
 * `true` by `⇐`. */
let test_rows_carry_the_relation = () => {
  let f =
    Fixture.mk(
      implication_facts ++ {|<== rewrite h end; rewrite hb end in t|},
    );
  let rows = Rows.all(f.rows);
  let steps =
    List.filter(
      ~f=(row: Rows.t) => row.kind != Hole && row.kind != End,
      rows,
    );
  let rec above = (rows: list(Rows.t)) =>
    switch (rows) {
    | [{step: {term: Related(ImpliedBy, _), _}, _} as row, next, ..._] => (
        row,
        next,
      )
    | [_, ...rest] => above(rest)
    | [] => Alcotest.fail("no `<==` row")
    };
  let (implied_by, _) = above(rows);
  check(
    bool,
    "the row below reads a written ⇐",
    true,
    Rows.relation_to_above(Some(implied_by))
    == {
         relation: ImpliedBy,
         written: true,
         wrong: false,
       },
  );
  check(
    bool,
    "the steps taken together relate by ⇐",
    true,
    Rows.relation(steps) == ImpliedBy,
  );
};

let sq = {|theorem sq = forall a: Int -> 0 <= a * a proof ? in
theorem le_succ = forall a: Int -> a <= a + 1 proof ? in
theorem pred_lt = forall a: Int -> a > a - 1 proof ? in
|};

let has_mismatch = (~expected, ~actual, pm, proof) =>
  has_mark_kind(pm, proof, m =>
    m
    == ProofMark.RelationMismatch({
         expected,
         actual,
       })
  );

/* An unfinished subproof may still have made a one-way step. A
 * surrounding prefix cannot turn it into an equation. */
let check_bad_relation = (~expected, ~actual, src, ()) => {
  let (pm, proof) = run_named("t", src);
  check_status("unsupported relation", Incomplete, pm, proof);
  check(
    bool,
    "the step is marked",
    true,
    has_mismatch(~expected, ~actual, pm, proof),
  );
};

let check_bad_domain = (src, ()) => {
  let (pm, proof) = run_named("t", src);
  check_status("different domains", Incomplete, pm, proof);
  check(
    bool,
    "the rule doesn't apply",
    true,
    has_mark_kind(
      pm,
      proof,
      fun
      | RuleDoesNotApply(_) => true
      | _ => false,
    ),
  );
};

let ff = {|theorem ff = false ==> true proof step in
|};

/* All pairs of unit values are equal, but not all pairs of Booleans.
 * The round trip through `and_true` gives the goal fresh ids. */
let fresh_goal = domain =>
  {|theorem t = (forall u: () -> forall v: () -> u == v)
  ==> (forall x: |}
  ++ domain
  ++ {| -> forall y: |}
  ++ domain
  ++ {| -> x == y) proof
  assume h = forall u: () -> forall v: () -> u == v =>
  rewriteleft and_true end; rewrite and_true end;
  forall a => forall b => <== rewrite h end in t|};

/* In `0 < x * x + 1`, `x * x >= 0` lifts through `+ 1` and `0 < _` to
 * `0 < 0 + 1` implying the goal. */
let test_order_step_lifts_out_of_focus = () => {
  let (pm, proof) =
    run_named(
      "t",
      sq
      ++ {|theorem t = forall x: Int -> 0 < x * x + 1 proof at x * x do >= rewriteleft sq end end; at 0 + 1 do step end; step in t|},
    );
  check_mark_free("the proof", pm, proof);
  check(bool, "the goal reaches true", true, reaches_true(pm, proof));
};

/* Unwritten, the focus asks its step for the relation it needs. */
let test_focus_infers_the_relation = () => {
  let (pm, proof) =
    run_named(
      "t",
      sq
      ++ {|theorem t = forall x: Int -> 0 < x * x + 1 proof at x * x do rewriteleft sq end end; at 0 + 1 do step end; step in t|},
    );
  check_mark_free("the proof", pm, proof);
  check(bool, "the goal reaches true", true, reaches_true(pm, proof));
};

/* Must not prove: `<=` where the focus needs `>=`. */
let test_written_mismatch = () => {
  let (pm, proof) =
    run_named(
      "t",
      sq
      ++ {|theorem t = forall x: Int -> 0 < x * x + 1 proof at x * x do <= rewrite le_succ end end in t|},
    );
  check(
    bool,
    "the step is marked",
    true,
    has_mismatch(~expected=Ge, ~actual=Le, pm, proof),
  );
  check(bool, "the goal doesn't reach true", false, reaches_true(pm, proof));
};

/* Must not prove: unwritten, a rule that only gives `<=` doesn't apply
 * where the focus needs `>=`. */
let test_inferred_mismatch = () => {
  let (pm, proof) =
    run_named(
      "t",
      sq
      ++ {|theorem t = forall x: Int -> 0 < x * x + 1 proof at x * x do rewrite le_succ end end in t|},
    );
  check(
    bool,
    "the step is marked",
    true,
    has_mismatch(~expected=Ge, ~actual=Le, pm, proof),
  );
  check(bool, "the goal doesn't reach true", false, reaches_true(pm, proof));
};

/* Must not prove: an order step on the whole goal. */
let test_order_step_on_the_goal = () => {
  let (pm, proof) =
    run_named(
      "t",
      sq
      ++ {|theorem t = forall x: Int -> 0 < x * x + 1 proof >= rewriteleft sq end in t|},
    );
  check(
    bool,
    "the step is marked",
    true,
    has_mismatch(~expected=ImpliedBy, ~actual=Ge, pm, proof),
  );
  check(bool, "the goal doesn't reach true", false, reaches_true(pm, proof));
};

/* Must not prove: a written `>` isn't met by an equal step. */
let test_strict_needs_a_strict_step = () => {
  let (pm, proof) =
    run_named(
      "t",
      {|theorem t = 0 < 1 + 1 proof at 1 + 1 do > step end in t|},
    );
  check(
    bool,
    "the step is marked",
    true,
    has_mismatch(~expected=Gt, ~actual=Equal, pm, proof),
  );
  check(bool, "the goal doesn't reach true", false, reaches_true(pm, proof));
};

/* Must not prove: `p > p - 1` gives only `p + c >= p - 1 + c`, as `c`
 * may not evaluate. */
let test_strict_lifts_as_non_strict = () => {
  let (pm, proof) =
    run_named(
      "t",
      sq
      ++ {|theorem t = forall p: Int -> forall c: Int -> p + c >= p + c proof at p + c do > at p do > rewrite pred_lt end end end in t|},
    );
  check(
    bool,
    "the inner focus is marked",
    true,
    has_mismatch(~expected=Gt, ~actual=Ge, pm, proof),
  );
};

/* Must not prove: `*` has no law, as its other operand may be
 * negative. */
let test_no_law_lifts_through_times = () => {
  let (pm, proof) =
    run_named(
      "t",
      sq
      ++ {|theorem t = forall x: Int -> forall y: Int -> 0 <= x * (y + 1) proof at y + 1 do >= rewriteleft le_succ end end in t|},
    );
  check(
    bool,
    "the focus is marked",
    true,
    has_mark_kind(
      pm,
      proof,
      fun
      | ProofMark.NotLiftable({relation: Ge, _}) => true
      | _ => false,
    ),
  );
  check(bool, "the goal doesn't reach true", false, reaches_true(pm, proof));
};

/* An order step lifts through the comparison, then the `&&` around it. */
let test_order_step_lifts_through_and = () => {
  let (pm, proof) =
    run_named(
      "t",
      sq
      ++ {|theorem t = forall x: Int -> (0 < x * x + 1) && true proof at x * x do >= rewriteleft sq end end; at 0 + 1 do step end; at 0 < 1 do step end; step in t|},
    );
  check_mark_free("the proof", pm, proof);
  check(bool, "the goal reaches true", true, reaches_true(pm, proof));
};

/* Under `!`, the comparison has to step to one it implies, so `x * x`
 * steps down. */
let test_not_turns_the_step_around = () => {
  let (pm, proof) =
    run_named(
      "t",
      sq
      ++ {|theorem t = forall x: Int -> !(x * x < 0) proof at x * x do rewriteleft sq end end; at 0 < 0 do step end; step in t|},
    );
  check_mark_free("the proof", pm, proof);
  check(bool, "the goal reaches true", true, reaches_true(pm, proof));
};

/* Left of `==>`, a `==>` step strengthens the premise's consequence. */
let test_implies_step_left_of_implication = () => {
  let (pm, proof) =
    run_named(
      "t",
      {|theorem t = forall x: Int -> 0 < x ==> 0 <= x proof at 0 < x do ==> rewrite le_of_lt end end; assume h = 0 <= x => rewrite h end in t|},
    );
  check_mark_free("the proof", pm, proof);
  check(bool, "the goal reaches true", true, reaches_true(pm, proof));
};

/* Must not prove: under `!`, a `<==` step would turn the goal
 * `!(0 <= x * x + 1)`, false, into `!false`. */
let test_implied_by_under_not = () => {
  let (pm, proof) =
    run_named(
      "t",
      {|theorem ff = forall a: Bool -> false ==> a proof ? in
theorem t = forall x: Int -> !(0 <= x * x + 1) proof at 0 <= x * x + 1 do <== rewrite ff end end; step in t|},
    );
  check(
    bool,
    "the step is marked",
    true,
    has_mismatch(~expected=Implies, ~actual=ImpliedBy, pm, proof),
  );
  check(bool, "the goal doesn't reach true", false, reaches_true(pm, proof));
};

/* A step under a `forall` of the goal holds for every value of its
 * binder, so it lifts out. */
let test_step_lifts_out_of_forall = () => {
  let (pm, proof) =
    run_named(
      "t",
      sq
      ++ {|theorem t = (forall y: Int -> 0 < y * y + 1) && true proof at y * y do >= rewriteleft sq end end in t|},
    );
  check_mark_free("the proof", pm, proof);
  check_exp(
    "the goal after the focus",
    "(forall y: Int -> 0 < 0 + 1) && true",
    outgoing(pm, proof),
  );
};

/* `<=` then `>=` relate nothing: both steps are marked. */
let test_inconsistent_steps = () => {
  let (pm, proof) =
    run_named(
      "t",
      sq
      ++ {|theorem t = forall x: Int -> forall y: Int -> 0 <= x * (y + 1) proof at y + 1 do <= rewrite le_succ end; >= rewriteleft le_succ end end in t|},
    );
  let marked =
    ProofMap.error_ids(pm)
    |> List.filter(~f=id =>
         List.exists(
           ~f=
             fun
             | ProofMark.RelationsInconsistent({first: Le, second: Ge}) =>
               true
             | _ => false,
           ProofMap.marks_of(id, pm),
         )
       );
  check(int, "both steps are marked", 2, List.length(marked));
  check(bool, "the goal doesn't reach true", false, reaches_true(pm, proof));
};

/* The row below a mismatched step shows its written relation, red. */
let test_rows_mark_a_wrong_relation = () => {
  let f =
    Fixture.mk(
      sq
      ++ {|theorem t = forall x: Int -> 0 < x * x + 1 proof at x * x do <= rewrite le_succ end end in t|},
    );
  let rows = Rows.all(f.rows);
  check(
    bool,
    "a row reads a wrong ≤",
    true,
    List.exists(
      ~f=
        row =>
          Rows.relation_to_above(Some(row))
          == {
               relation: Le,
               written: true,
               wrong: true,
             },
      rows,
    ),
  );
};

let tests = (
  "Evaluator.Relations",
  [
    test_case(
      "a hole cannot turn <== into equality",
      `Quick,
      check_bad_relation(
        ~expected=Equal,
        ~actual=ImpliedBy,
        ff
        ++ {|theorem t = true == false proof
  at true do == (alias h = ff => <== rewrite h end; ?) end;
  rewrite refl end in t|},
      ),
    ),
    test_case(
      "a hole cannot turn ==> under ! into equality",
      `Quick,
      check_bad_relation(
        ~expected=Equal,
        ~actual=ImpliedBy,
        ff
        ++ {|theorem t = !false == !true proof
  at !false do == (alias h = ff => at false do ==> rewrite h end end; ?) end;
  rewrite refl end in t|},
      ),
    ),
    test_case(
      "a hole cannot turn a lifted order step into equality",
      `Quick,
      check_bad_relation(
        ~expected=Equal,
        ~actual=ImpliedBy,
        {|theorem lt = 0 < 1 proof step in
theorem t = (0 < 1) == (1 < 1) proof
  at 0 < 1 do == (alias h = lt => at 0 do < rewrite h end end; ?) end;
  rewrite refl end in t|},
      ),
    ),
    test_case(
      "a hole does not supply a strict step",
      `Quick,
      check_bad_relation(
        ~expected=Gt,
        ~actual=Equal,
        {|theorem t = 0 < 1 + 1 proof at 1 + 1 do > (?; step) end; step in t|},
      ),
    ),
    test_case(
      "a hole cannot reverse an implication under !",
      `Quick,
      check_bad_relation(
        ~expected=Implies,
        ~actual=ImpliedBy,
        ff
        ++ {|theorem t = !true proof
  at true do ==> (alias h = ff => <== rewrite h end; ?) end; step in t|},
      ),
    ),
    test_case(
      "forward implication checks quantified domains",
      `Quick,
      check_bad_domain(
        {|theorem t = ((forall x: Bool -> forall y: Bool -> x == y) ==> false)
  ==> (forall a: () -> forall b: () -> a == b) ==> false proof
  assume h = (forall x: Bool -> forall y: Bool -> x == y) ==> false =>
  at (forall a: () -> forall b: () -> a == b) do ==> rewrite h end end;
  step in t|},
      ),
    ),
    test_case(
      "forward implication checks existential domains under negation",
      `Quick,
      check_bad_domain(
        {|theorem t = (!(forall a: () -> forall b: () -> a == b) ==> false)
  ==> !(forall x: Bool -> forall y: Bool -> x == y) ==> false proof
  assume h = !(forall a: () -> forall b: () -> a == b) ==> false =>
  at !(forall x: Bool -> forall y: Bool -> x == y) do ==> rewrite h end end;
  step in t|},
      ),
    ),
    test_case(
      "forward implication checks the predicate's domain in exists",
      `Quick,
      check_bad_domain(
        {|theorem t = (exists(([], fun (x: Int) -> x == x)) ==> false)
  ==> exists(([], fun (b: Bool) -> b == b)) ==> false proof
  assume h = exists(([], fun (x: Int) -> x == x)) ==> false =>
  at exists(([], fun (b: Bool) -> b == b)) do ==> rewrite h end end;
  step in t|},
      ),
    ),
    test_case(
      "fresh rewrite results retain binder types",
      `Quick,
      check_bad_domain(fresh_goal("Bool")),
    ),
    test_case(
      "fresh binders in the same domain still match",
      `Quick,
      () => {
        let (pm, proof) = run_named("t", fresh_goal("()"));
        check_proven("same domain", pm, proof);
      },
    ),
    test_case(
      "<== rewrite turns an implication's conclusion into its premise",
      `Quick,
      test_rewrite_turns_conclusion_into_premise,
    ),
    test_case(
      "<== leaves a lemma's premise as the goal",
      `Quick,
      test_premise_becomes_the_goal,
    ),
    test_case(
      "without <==, a lemma's premise is a side condition",
      `Quick,
      test_without_prefix_premise_is_a_condition,
    ),
    test_case(
      "<== binds tighter than ;",
      `Quick,
      test_prefix_binds_tighter_than_seq,
    ),
    test_case(
      "must not prove: <== doesn't use an implication's converse",
      `Quick,
      test_converse_is_refused,
    ),
    test_case(
      "<== lifts out of &&",
      `Quick,
      test_implied_by_lifts_out_of_and,
    ),
    test_case(
      "must not prove: a <== citation's instantiation is gated",
      `Quick,
      test_instantiation_is_gated,
    ),
    test_case(
      "stepper rows carry a <== step's relation",
      `Quick,
      test_rows_carry_the_relation,
    ),
    test_case(
      ">= lifts out of a focus to imply the goal",
      `Quick,
      test_order_step_lifts_out_of_focus,
    ),
    test_case(
      "a focus infers the relation its step needs",
      `Quick,
      test_focus_infers_the_relation,
    ),
    test_case(
      "must not prove: <= where the focus needs >=",
      `Quick,
      test_written_mismatch,
    ),
    test_case(
      "must not prove: an unwritten <= where the focus needs >=",
      `Quick,
      test_inferred_mismatch,
    ),
    test_case(
      "must not prove: an order step on the whole goal",
      `Quick,
      test_order_step_on_the_goal,
    ),
    test_case(
      "must not prove: > with an equal step",
      `Quick,
      test_strict_needs_a_strict_step,
    ),
    test_case(
      "must not prove: a strict step lifts through + as non-strict",
      `Quick,
      test_strict_lifts_as_non_strict,
    ),
    test_case(
      "must not prove: no law lifts out of *",
      `Quick,
      test_no_law_lifts_through_times,
    ),
    test_case(
      ">= lifts through a comparison and &&",
      `Quick,
      test_order_step_lifts_through_and,
    ),
    test_case(
      "under !, a focus asks for the step the other way",
      `Quick,
      test_not_turns_the_step_around,
    ),
    test_case(
      "==> left of an implication",
      `Quick,
      test_implies_step_left_of_implication,
    ),
    test_case(
      "must not prove: <== under !",
      `Quick,
      test_implied_by_under_not,
    ),
    test_case(
      "a step lifts out of a forall",
      `Quick,
      test_step_lifts_out_of_forall,
    ),
    test_case("<= then >= are both marked", `Quick, test_inconsistent_steps),
    test_case(
      "stepper rows mark a wrong relation",
      `Quick,
      test_rows_mark_a_wrong_relation,
    ),
  ],
);
