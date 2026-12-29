open Util;

/* The ways a proof step can go wrong during checking (ProofCheck), as
   opposed to the statics' `Mark.t`. Stored in `ProofMap.entry.marks` and
   rendered like statics errors. */

/* Declaration order is the priority order (for the cursor inspector and
   error selection): earlier constructors have higher priority, as in
   `Mark.re`. */
[@deriving (show({with_path: false}), sexp, yojson, variants)]
type t =
  /* Propagation break: this step can't act because the incoming goal is
   * missing (an earlier step failed, or we're inside an unprovable
   * forall). */
  | MissingIncoming
  /* The proof term itself is malformed syntax (Invalid/MultiHole) —
   * distinct from an EmptyHole, which is an intentionally-incomplete
   * proof and carries no mark. */
  | MalformedProofTerm
  /* Axiom: equality argument isn't a resolvable name. */
  | MalformedEqualityName
  /* Axiom: the named equality rule is not in scope. */
  | UnknownEquality(string)
  /* Axiom / revert / alias: the cited theorem mentions variables the
   * program has rebound since it was stated (`rebound`), so it is about
   * their earlier bindings. */
  | CitesCaptured({
      theorem: string,
      rebound: list(string),
    })
  /* Axiom: the rule exists but doesn't unify with the target in the
   * chosen direction. */
  | RuleDoesNotApply({
      equality: string,
      direction: Direction.t,
    })
  /* Axiom: a rule matched, but the match and any `with` clause left some
   * of its binders unassigned, so the rewrite would bring them into the
   * goal free. */
  | UnderdeterminedInstantiation({equality: string})
  /* Axiom / revert: a `with <var> = <exp>` clause named something that
   * is not a binder of the cited rule (axiom) or of the reverted fact
   * (revert). The goal passes through, as with the other citation marks.
   * `var` is the offending name, or "?" for a non-variable slot. */
  | UnknownInstantiationVar({
      equality: string,
      var: string,
    })
  /* Revert: a `with` clause was supplied but the in-scope fact has no
   * `forall` to eliminate. */
  | RevertFactNotQuantified({var: string})
  /* Algebra: Float-typed rewrites are refused, because Z3's arithmetic
   * isn't IEEE arithmetic. */
  | FloatAlgebrite
  /* Algebra: the goal mentions a function's parameter under the `fun`
   * that binds it, which may stand for an unfinished computation
   * (`SemanticCtx.unevaluated`). Z3's arithmetic holds only for values:
   * `x - x == 0` is false when `x` diverges. */
  | AlgebraUnevaluated({var: string})
  /* Algebra: Z3 doesn't prove the goal equal to the replacement, so the
   * step is refused rather than taken on trust. The step may be false,
   * take more than Z3's work limit, or be outside what Z3 reads
   * (`ProofCheck.Algebra`): there is no disproof, so these read the
   * same. */
  | AlgebraUnverified
  /* Focus: the goal has no match of `selector` at `index`, counting
   * matches from 0, left to right. */
  | PatternNotFound({
      selector: Exp.t,
      index: int,
    })
  /* A step relates its goals by `actual` where its prefix, or the focus
   * it is in, asks for `expected`. */
  | RelationMismatch({
      expected: Relation.t,
      actual: Relation.t,
    })
  /* Two steps in sequence relate their goals in ways no law composes,
   * like `<=` then `>=`. Both are marked. */
  | RelationsInconsistent({
      first: Relation.t,
      second: Relation.t,
    })
  /* Focus: no law lifts the body's step out of `around`, the node of the
   * goal the selected part is in. */
  | NotLiftable({
      relation: Relation.t,
      around: Exp.t,
    })
  /* Eval: the root of the goal isn't a redex, even after the steps the
   * stepper hides (variable lookups and the like). */
  | NothingToStep
  /* Forall: incoming goal isn't a `forall`/`fun`-binder. */
  | ExpectedForallGoal
  /* Assume: incoming goal isn't `<assumption> ==> ...`. */
  | ExpectedImplicationGoal({assumption: Exp.t})
  /* Induction: a variable the case pattern binds is
   * also free in the goal it would be put around, so it would capture
   * that use. */
  | BinderCaptures({var: string})
  /* Generalize: the argument isn't a bare in-scope variable (a peeled
   * binder that can be re-quantified). */
  | MalformedGeneralize
  /* Revert: no in-scope fact matches the reverted expression. Less
   * urgent than a broken axiom citation, more urgent than the structural
   * induction marks. */
  | UnknownFactReverted
  /* Induction: cases don't cover the scrutinee's type. */
  | InductionNotExhaustive
  /* Induction: the scrutinee's type could not be positively determined
   * (no statics info, or `Unknown` after normalization — an unannotated
   * quantifier binder, a type hole, an alias resolving to a hole), so
   * there is no constructor set for the cases to exhaust. The case
   * split's soundness argument needs to know what the scrutinee ranges
   * over: `| true | false` only reduces `forall b -> P(b)` to
   * `P(true) && P(false)` if `b` really is a boolean, so the checker
   * doesn't guess a type from the patterns. Distinct from
   * `InductionNotExhaustive` because the remedy is to annotate the
   * binder, not to add a case. */
  | InductionScrutineeUntyped;

/* Whether the mark is about how a step relates its goals. */
let is_relation: t => bool =
  fun
  | RelationMismatch(_)
  | RelationsInconsistent(_)
  | NotLiftable(_) => true
  | MissingIncoming
  | MalformedProofTerm
  | MalformedEqualityName
  | UnknownEquality(_)
  | CitesCaptured(_)
  | RuleDoesNotApply(_)
  | UnderdeterminedInstantiation(_)
  | UnknownInstantiationVar(_)
  | RevertFactNotQuantified(_)
  | FloatAlgebrite
  | AlgebraUnevaluated(_)
  | AlgebraUnverified
  | PatternNotFound(_)
  | NothingToStep
  | ExpectedForallGoal
  | ExpectedImplicationGoal(_)
  | BinderCaptures(_)
  | MalformedGeneralize
  | UnknownFactReverted
  | InductionNotExhaustive
  | InductionScrutineeUntyped => false;

let compare = (a: t, b: t): int =>
  Int.compare(Variants.to_rank(a), Variants.to_rank(b));

let highest = (marks: list(t)): option(t) =>
  switch (marks) {
  | [] => None
  | [h, ...tl] =>
    Some(
      List.fold_left(
        ~f=(best, cur) => compare(cur, best) < 0 ? cur : best,
        ~init=h,
        tl,
      ),
    )
  };
