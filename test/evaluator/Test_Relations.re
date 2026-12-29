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

module Picker = Web.StepperPicker;

let hole_row = (f: Fixture.t) =>
  switch (List.filter(~f=(row: Rows.t) => row.kind == Hole, Fixture.all(f))) {
  | [row] => row
  | _ => Alcotest.fail("expected one hole")
  };

/* The row above `row` in the rows drawn in order. */
let row_above = (f: Fixture.t, row: Rows.t) => {
  let rec go = (prev, rows: list(Rows.t)) =>
    switch (rows) {
    | [r, ...rest] => r.key == row.key ? prev : go(Some(r), rest)
    | [] => None
    };
  go(None, Fixture.all(f));
};

let offered = (f: Fixture.t) => {
  let hole = hole_row(f);
  Rows.offered(
    ~above=Rows.relation_to_above(row_above(f, hole)),
    Rows.asked(hole),
  );
};

/* A hole in a focus on an Int part is asked for the relation the focus
 * needs; the box offers it, and checks its steps against it. */
let test_hole_in_focus_asks_for_the_relation = () => {
  let f =
    Fixture.mk(
      sq
      ++ {|theorem t = forall x: Int -> 0 < x * x + 1 proof at x * x do ? end in t|},
    );
  let hole = hole_row(f);
  check(
    bool,
    "the hole is asked for >=",
    true,
    Rows.asked(hole) == Some(Ge),
  );
  check(bool, "the box offers >=", true, offered(f) == Some(Ge));
  let goal = Fixture.goal(f, hole);
  let rewrite_sq =
    Proof.fresh(
      Picker.Terms.axiom_step(~direction=Util.Direction.Left, ~equality="sq"),
    );
  check(
    bool,
    "an order step checks there",
    true,
    Picker.check(goal, goal.written, rewrite_sq) != None,
  );
  check(
    bool,
    "but not where `<==` is asked for",
    true,
    Picker.check(
      {
        ...goal,
        asked: Some(ImpliedBy),
      },
      goal.written,
      rewrite_sq,
    )
    == None,
  );
};

/* After a `<==` step, the box offers `<==` again; at the start of a
 * proof, nothing. */
let test_box_offers_implied_by_after_one = () => {
  check(
    bool,
    "after <==",
    true,
    offered(Fixture.mk(implication_facts ++ {|<== rewrite h end; ? in t|}))
    == Some(ImpliedBy),
  );
  check(
    bool,
    "at the start",
    true,
    offered(Fixture.mk({|theorem t = 1 + 1 == 2 proof ? in t|})) == None,
  );
};

/* A step in a focus on an Int part can be written with `==` or the
 * order the part needs; the box's prefix keeps the steps it offers to
 * those that relate by it. */
let test_prefix_filters_steps = () => {
  let f =
    Fixture.mk(
      sq
      ++ {|theorem t = forall x: Int -> 0 < x * x + 1 proof at x * x do ? end in t|},
    );
  let goal = Fixture.goal(f, hole_row(f));
  check(
    bool,
    "the choices",
    true,
    Rows.choices(goal.asked) == [Equal, Ge, Gt],
  );
  let rewrite_sq =
    Proof.fresh(
      Picker.Terms.axiom_step(~direction=Util.Direction.Left, ~equality="sq"),
    );
  let checks = prefix =>
    Picker.check(
      {
        ...goal,
        prefix,
      },
      goal.written,
      rewrite_sq,
    )
    != None;
  check(bool, "with >=", true, checks(Some(Ge)));
  check(bool, "not with >", false, checks(Some(Gt)));
};

/* Choosing a relation from a step's glyph writes it before the step, in
 * place of any there, or takes it away. */
let test_relate_rewrites_the_prefix = () => {
  let step = Proof.fresh(EvalStep);
  let written = (patch: Haz3lcore.EditorTransform.patch) =>
    switch (patch) {
    | ProofPatch({replacement, _}) => replacement
    | ExpPatch(_)
    | ProofRemovePatch(_) => Alcotest.fail("expected a step written")
    };
  /* The relation written before `step`, which stays as it was. */
  let relation = (p: Proof.t) =>
    if (phys_equal(p, step)) {
      None;
    } else if (phys_equal(Proof.unrelated(p), step)) {
      switch (p.term) {
      | Related(r, _) => Some(r)
      | _ => None
      };
    } else {
      Alcotest.fail("the step itself was rewritten");
    };
  let related = written(Picker.Patches.relate(step, Some(Ge)));
  check(bool, "wrapped", true, relation(related) == Some(Ge));
  check(
    bool,
    "replaced",
    true,
    relation(written(Picker.Patches.relate(related, Some(Gt))))
    == Some(Gt),
  );
  check(
    bool,
    "taken away",
    true,
    relation(written(Picker.Patches.relate(related, None))) == None,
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
    test_case(
      "a hole in a focus is asked for the relation it needs",
      `Quick,
      test_hole_in_focus_asks_for_the_relation,
    ),
    test_case(
      "the box offers <== after a <== step",
      `Quick,
      test_box_offers_implied_by_after_one,
    ),
    test_case(
      "the box's prefix filters its steps",
      `Quick,
      test_prefix_filters_steps,
    ),
    test_case(
      "choosing a relation rewrites the step's prefix",
      `Quick,
      test_relate_rewrites_the_prefix,
    ),
  ],
);
