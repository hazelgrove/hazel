open Alcotest;
open Language;
open Test_ProofMap.Harness;

/* The `revert` proof step and the boolean reading of facts.
 *
 * `revert F => body` moves an in-scope fact back into the goal: the
 * body's incoming goal is `F ==> G`. It is the inverse of assume's
 * implication intro, sound and complete (F holds here, so
 * `(F ==> G) == G`), hence obligation-free, and it lets eval and rewrite
 * steps, which work only on the goal, compute with a hypothesis.
 *
 * Also covered: inductive hypotheses for recursive ADTs. */

/* --- Ex falso: revert a fact, contradict it in the goal, eval ---------- */

/* Two assumed equations that cannot both hold. Reverting the second puts
 * it in the goal, where the first (still in scope, as a rewrite rule)
 * turns it into `0 == 1`; evaluation then falsifies the antecedent and
 * McCarthy-collapses the implication. This is the ex-falso idiom the step
 * exists for: no absurdity rule, just "move it into the goal and
 * compute". */
/* The outer assumption needs a name of its own (`h0`): under the inner
   one's name it would be shadowed, and citing that name here would
   rewrite `n` to `1` rather than to `0`. */
let ex_falso_src = "theorem t = forall n: Int -> n == 0 ==> n == 1 ==> false proof assume h0 = n == 0 => assume h = n == 1 => revert n == 1 => at n do rewrite h0 end end; at 0 == 1 do step end; at false ==> false do step end in t";

let test_ex_falso = () => {
  let (pm, proof) = run_named("t", ex_falso_src);
  check_mark_free("revert ex falso", pm, proof);
  /* revert itself incurs nothing; the two assumes are intros. */
  check_obligation_count("revert ex falso", 0, pm, proof);
  check_proven("revert ex falso is Proven", pm, proof);
};

/* --- The reverted fact stays in scope ---------------------------------- */

/* Reverting doesn't consume the fact: it is still citable as a rewrite
 * rule inside the body, and still discharges obligations by lookup. */
let stays_in_scope_src = "theorem t = forall n: Int -> n == 0 ==> 1 == 1 proof assume h = n == 0 => revert n == 0 => at n do rewrite h end end; at 0 == 0 do step end; step; step in t";

let test_revert_keeps_fact = () => {
  let (pm, proof) = run_named("t", stays_in_scope_src);
  check_mark_free("revert keeps the fact in scope", pm, proof);
  check_proven("revert keeps the fact in scope: Proven", pm, proof);
};

/* --- No matching fact: mark and pass through -------------------------- */

let unknown_src = "theorem t = forall n: Int -> n == 0 ==> 1 == 1 proof assume h = n == 0 => revert n == 7 => ? in t";

let test_revert_unknown = () => {
  let (pm, proof) = run_named("t", unknown_src);
  if (!
        has_mark_kind(
          pm,
          proof,
          fun
          | ProofMark.UnknownFactReverted => true
          | _ => false,
        )) {
    Alcotest.fail("reverting a fact that is not in scope should mark");
  };
  check_obligation_count(
    "revert of an unknown fact incurs nothing",
    0,
    pm,
    proof,
  );
};

/* --- Bare-boolean theorem conclusions used as rules ------------------- */

/* The reading is uniform: it applies to every rule, not just to
 * hypotheses. A theorem whose statement concludes in a bare boolean is
 * therefore usable as a rewrite rule by a later theorem, with no
 * `== true` anywhere in the source. `lem`'s own proof is a hole — a
 * rule's usability does not depend on its proof being finished, which is
 * what lets these tests be about the rule mechanism alone. */
let lem_bare = "theorem lem = forall x: Int -> x * 0 != 1 proof ? in ";

/* The same lemma with the reading spelled out as an Equality. Every
 * assertion below is made against both, and they must agree. */
let lem_eq = "theorem lem = forall x: Int -> (x * 0 != 1) == true proof ? in ";

/* Forward (`rewrite`): the conclusion instance rewrites to `true`. */
let fwd_src = "theorem t = 7 * 0 != 1 proof at 7 * 0 != 1 do rewrite lem end end in t";

/* Reverse (`rewriteleft`): a `true` in the goal rewrites to the conclusion
 * instance. Enabled for explicit citations only; rule discovery
 * suppresses it, since `true` occurs everywhere
 * (`ProofRule.Rewrite.matches`). The `with` clause supplies the
 * instantiation that matching on a bare `true` can't recover, and
 * evaluation then brings the instance back to `true`. */
let rev_src = "theorem t = true proof at true do rewriteleft lem with x = 3 end end; at 3 * 0 do step end; at 0 != 1 do step end in t";

let check_rule_use = (label: string, prelude: string, body: string) => {
  let (pm, proof) = run_named("t", prelude ++ body);
  check_mark_free(label, pm, proof);
  check_obligation_count(
    label ++ ": unconditional rule incurs nothing",
    0,
    pm,
    proof,
  );
  check_proven_given_lemmas(label ++ ": Proven", pm, proof);
};

let test_bare_bool_theorem_as_rule_forward = () => {
  check_rule_use(
    "bare-boolean theorem as a rule, forward",
    lem_bare,
    fwd_src,
  );
  /* An Equality-concluding rule behaves identically. */
  check_rule_use("the `== true` spelling, forward", lem_eq, fwd_src);
};

let test_bare_bool_theorem_as_rule_reverse = () => {
  check_rule_use(
    "bare-boolean theorem as a rule, reverse",
    lem_bare,
    rev_src,
  );
  check_rule_use("the `== true` spelling, reverse", lem_eq, rev_src);
};

/* Negative control: the reading is gated. A conclusion that is not a
 * boolean proposition stays `Other`, which can't rewrite, so citing such
 * a rule marks rather than rewriting the term to `true`. */
let non_bool_src =
  "theorem lem = forall x: Int -> x * 0 proof ? in "
  ++ "theorem t = 7 * 0 != 1 proof at 7 * 0 do rewrite lem end end in t";

let test_non_bool_conclusion_stays_inert = () => {
  let (pm, proof) = run_named("t", non_bool_src);
  if (!
        has_mark_kind(
          pm,
          proof,
          fun
          | ProofMark.RuleDoesNotApply(_) => true
          | _ => false,
        )) {
    Alcotest.fail(
      "a non-boolean conclusion gained a rewrite reading\n" ++ dump(pm, proof),
    );
  };
};

/* A goal that is an instance of a whole implication or equation, rather
 * than of its conclusion or one side, is proved by citing it. */
let test_whole_statement_instance = () => {
  check_rule_use(
    "an implication's instance",
    "theorem lem = forall x: Int -> x > 0 ==> x * 0 != 1 proof ? in ",
    "theorem t = forall y: Int -> y > 0 ==> y * 0 != 1 proof rewrite lem end in t",
  );
  check_rule_use(
    "an equation's instance",
    "theorem lem = forall x: Int -> x * 0 == 0 proof ? in ",
    "theorem t = forall y: Int -> y * 0 == 0 proof rewrite lem end in t",
  );
  check_rule_use(
    "an instance of an implication concluding `a == b`",
    "theorem lem = forall a: Int -> forall b: Int -> a > b ==> b > a ==> a == b proof ? in ",
    "theorem t = forall x: Int -> forall y: Int -> x > y ==> y > x ==> x == y proof rewrite lem end in t",
  );
};

/* A goal that is an instance of an equation a rule concludes is proved by
 * citing it where the rule's assumption is in scope. */
let test_conclusion_instance = () => {
  let lem = "theorem lem = forall a: Int -> forall b: Int -> a >= b && b >= a ==> a == b proof algebra true end in ";
  let (pm, proof) =
    run_named(
      "t",
      lem
      ++ "theorem t = forall x: Int -> forall y: Int -> x >= y && y >= x ==> x == y proof assume h = x >= y && y >= x => rewrite lem end in t",
    );
  check_mark_free("an instance of a conclusion", pm, proof);
  check_proven("an instance of a conclusion: Proven", pm, proof);
  let (pm, proof) =
    run_named(
      "t",
      lem
      ++ "theorem t = forall x: Int -> forall y: Int -> x == y proof rewrite lem end in t",
    );
  check(
    list(string),
    "without its assumption in scope, it is left open",
    ["x >= y && y >= x"],
    ProofMap.pending_obligations(pm, proof)
    |> List.map(~f=(ob: Obligation.t) => print_exp(ob.goal)),
  );
};

/* A binder after an assumption is the rule's binder too. */
let test_binder_after_assumption = () => {
  let (pm, proof) =
    run_named(
      "t",
      "theorem lem = forall c: Int -> c > 0 ==> forall x: Int -> x * c == c * x proof assume hc = c > 0 => forall x => algebra true end in "
      ++ "theorem t = forall k: Int -> k > 0 ==> 5 * k == k * 5 proof assume h = k > 0 => at 5 * k do rewrite lem end end; rewrite refl end in t",
    );
  check_mark_free("a binder after an assumption", pm, proof);
  check_proven("a binder after an assumption: Proven", pm, proof);
};

/* --- Recursive-ADT inductive hypotheses ------------------------------- */

/* `induction e` on a recursive ADT installs an IH per recursive
 * sub-pattern, although the sub-pattern's type (the unrolled `rec` form)
 * is not `Typ.fast_equal` to the scrutinee's (the alias). Reverting the
 * IH by its exact statement pins its shape. */
let adt_prelude = "type Nt = +Z+S(Nt) in let pos = fun e -> case e | Z => true | S(b) => true end in ";

let adt_ih_src =
  adt_prelude
  ++ "theorem t = forall e: Nt -> pos(e) proof induction e "
  ++ "| Z => at pos(Z) do step end "
  ++ "| S(b) => revert pos(b) => at pos(b) do rewrite ih_b end end; at true ==> pos(S(b)) do step end; at pos(S(b)) do step end "
  ++ "end in t";

let test_adt_ih = () => {
  let (pm, proof) = run_named("t", adt_ih_src);
  check_mark_free("ADT induction installs an IH", pm, proof);
  check_obligation_count("ADT IH citation incurs nothing", 0, pm, proof);
  check_proven("ADT induction with a cited IH is Proven", pm, proof);
};

/* Negative control: a statement that is not an installed fact marks, so
 * the test above is not vacuous. */
let adt_ih_neg_src =
  adt_prelude
  ++ "theorem t = forall e: Nt -> pos(e) proof induction e "
  ++ "| Z => ? "
  ++ "| S(b) => revert pos(e) => ? "
  ++ "end in t";

let test_adt_ih_negative = () => {
  let (pm, proof) = run_named("t", adt_ih_neg_src);
  if (!
        has_mark_kind(
          pm,
          proof,
          fun
          | ProofMark.UnknownFactReverted => true
          | _ => false,
        )) {
    Alcotest.fail("reverting a non-fact should still mark");
  };
};

/* An IH reverted by name is apart from the goal it was made from: a focus
 * on the goal's `same(S(b))` leaves the IH's `same(b)` alone. Rewriting
 * both would prove this false theorem, by `S(b) == Z ==> S(b) == Z`. */
let test_reverted_ih_is_apart = () => {
  let (pm, proof) =
    run_named(
      "t",
      "type Nt = +Z+S(Nt) in let same = fun e -> case e | Z => Z | S(b) => S(b) end in "
      ++ "theorem t = forall e: Nt -> same(e) == Z proof induction e "
      ++ "| Z => at same(Z) do step end; rewrite refl end "
      ++ "| S(b) => revert ih_b => at same(S(b)) do step end; algebra true end "
      ++ "end in t",
    );
  check(
    bool,
    "a false theorem is not proven",
    false,
    Poly.equal(ProofMap.full_status_of_proof(pm, proof), ProofMap.Proven),
  );
};

let tests = (
  "Evaluator.Revert",
  [
    test_case("revert + eval ex falso", `Quick, test_ex_falso),
    test_case(
      "revert keeps the fact in scope",
      `Quick,
      test_revert_keeps_fact,
    ),
    test_case("revert of an unknown fact marks", `Quick, test_revert_unknown),
    test_case(
      "bare-boolean theorem as a rule (forward), vs the == true spelling",
      `Quick,
      test_bare_bool_theorem_as_rule_forward,
    ),
    test_case(
      "bare-boolean theorem as a rule (reverse), vs the == true spelling",
      `Quick,
      test_bare_bool_theorem_as_rule_reverse,
    ),
    test_case(
      "a non-boolean conclusion stays inert",
      `Quick,
      test_non_bool_conclusion_stays_inert,
    ),
    test_case(
      "citing a fact proves an instance of the whole fact",
      `Quick,
      test_whole_statement_instance,
    ),
    test_case(
      "an instance of a rule's concluding equation is proved",
      `Quick,
      test_conclusion_instance,
    ),
    test_case(
      "a binder after an assumption is a binder of the rule",
      `Quick,
      test_binder_after_assumption,
    ),
    test_case("recursive-ADT induction installs IHs", `Quick, test_adt_ih),
    test_case("IH revert negative control", `Quick, test_adt_ih_negative),
    test_case(
      "focusing the goal leaves a reverted IH alone",
      `Quick,
      test_reverted_ih_is_apart,
    ),
  ],
);
