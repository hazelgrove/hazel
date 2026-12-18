open Alcotest;
open Language;
open Test_ProofMap.Harness;
open Poly;

/* `<== <step>`: the step may replace the goal with one that implies it. */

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
  | Seq({term: ImpliedBy(_), _}, _) => ()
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

/* Must not prove: inside `at`, a step must give back an equal part. */
let test_focus_refuses_implied_by = () => {
  let (pm, proof) =
    run_named(
      "t",
      lt_of_le
      ++ {|theorem t = forall x: Int -> (0 < x * x + 1) && true proof at 0 < x * x + 1 do <== rewrite lt_of_le end end in t|},
    );
  check(
    bool,
    "the focus is marked",
    true,
    has_mark_kind(pm, proof, m => m == ProofMark.ImpliedByInFocus),
  );
  check(bool, "the goal doesn't reach true", false, reaches_true(pm, proof));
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
    | [{step: {term: ImpliedBy(_), _}, _} as row, next, ..._] => (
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
    Rows.relation_to_above(Some(implied_by)) == (ImpliedBy, true),
  );
  check(
    bool,
    "the steps taken together relate by ⇐",
    true,
    Rows.relation(steps) == ImpliedBy,
  );
};

let tests = (
  "Evaluator.Relations",
  [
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
      "must not prove: <== inside at is refused",
      `Quick,
      test_focus_refuses_implied_by,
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
  ],
);
