[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Seq
  | AxiomStep
  | AlgebriteStep
  | EvalStep
  | Evaluate
  | Focus
  | Cases
  | Induction
  | Forall
  | Assume
  | Generalize
  | Witness
  | Obtain
  | Revert
  | Have
  | Alias
  | Parens;

include TermBase.Proof;

let fresh: term => t = IdTagged.fresh;

let rep_id: t => Id.t = IdTagged.rep_id;

/* The steps of an `explore <exp> end` written without `proof <steps>`:
 * an empty hole whose id is derived from the explore's, so that it is the
 * same on every parse. Writing a step there writes the `proof`. */
let explore_hole_id: Id.t => Id.t = Id.derive(~salt="explore-proof");
let explore_hole = (explore_id: Id.t): t =>
  IdTagged.mk_internal([explore_hole_id(explore_id)], EmptyHole: term);
let is_explore_hole = (~explore_id: Id.t, p: t): bool =>
  switch (p.term) {
  | EmptyHole => Id.equal(rep_id(p), explore_hole_id(explore_id))
  | _ => false
  };

let hole = (tms: list(TermBase.Any.t)): TermBase.Proof.term =>
  switch (tms) {
  | [] => EmptyHole
  | [_, ..._] => MultiHole(tms)
  };

let rec cls_of_term: Grammar.proof_term('a) => cls =
  fun
  | Invalid(_) => Invalid
  | EmptyHole => EmptyHole
  | MultiHole(_) => MultiHole
  | Seq(_, _) => Seq
  /* As `Exp.cls_of_term` does, report the form inside the parens. */
  | Parens(p) => cls_of_term(p.term)
  | AxiomStep(_) => AxiomStep
  | AlgebriteStep(_) => AlgebriteStep
  | Cases(_, _) => Cases
  | Induction(_, _) => Induction
  | Forall(_, _) => Forall
  | Assume(_, _, _) => Assume
  | Generalize(_, _) => Generalize
  | Witness(_, _) => Witness
  | Obtain(_, _, _, _) => Obtain
  | Revert(_, _, _) => Revert
  | Have(_, _, _, _) => Have
  | Alias(_, _, _) => Alias
  | EvalStep => EvalStep
  | Evaluate => Evaluate
  | Focus(_) => Focus;

/* The docs panel's title for a step: what the user types for it. */
let show_cls: cls => string =
  fun
  | Invalid => "Invalid proof"
  | MultiHole => "Broken proof"
  | EmptyHole => "? (unfinished proof)"
  | Seq => "; (one step, then the next)"
  | AxiomStep => "rewrite"
  | AlgebriteStep => "algebra"
  | Cases => "cases"
  | Induction => "induction"
  | Forall => "forall"
  | Assume => "assume"
  | Generalize => "generalize"
  | Witness => "witness"
  | Obtain => "obtain"
  | Revert => "revert"
  | Alias => "alias"
  | Have => "have"
  | Parens => "Parenthesized proof"
  | EvalStep => "step"
  | Evaluate => "evaluate"
  | Focus => "at";

/* Ignores parens and projectors, as `Exp.fast_equal` does. */
let fast_equal =
  Equality.(
    equality({
      ...syntactic_settings,
      ignore_parens: true,
      ignore_projectors: true,
    })
  ).
    proof;

/* The sub-proofs directly inside a proof, in source order. */
let children = (p: t): list(t) =>
  switch (p.term) {
  | EmptyHole
  | Invalid(_)
  | MultiHole(_)
  | AxiomStep(_)
  | AlgebriteStep(_)
  | EvalStep
  | Evaluate => []
  | Seq(p1, p2) => [p1, p2]
  | Focus({body, _})
  | Parens(body)
  | Forall(_, body)
  | Assume(_, _, body)
  | Generalize(_, body)
  | Witness(_, body)
  | Obtain(_, _, _, body)
  | Alias(_, _, body)
  | Revert(_, _, body) => [body]
  | Have(_, _, sub, body) => [sub, body]
  | Cases(_, cases)
  | Induction(_, cases) => List.map(~f=snd, cases)
  };

/* Is any step of this proof a hole? Holes in a step's arguments don't
 * count; see `args_have_hole`. */
let rec has_hole = (p: t): bool =>
  switch (p.term) {
  | EmptyHole
  | Invalid(_)
  | MultiHole(_) => true
  | Seq(_)
  | Parens(_)
  | AxiomStep(_)
  | AlgebriteStep(_)
  | EvalStep
  | Evaluate
  | Focus(_)
  | Cases(_)
  | Induction(_)
  | Forall(_)
  | Assume(_)
  | Generalize(_)
  | Witness(_)
  | Obtain(_)
  | Revert(_)
  | Have(_)
  | Alias(_) => List.exists(~f=has_hole, children(p))
  };

/* Do the step's own arguments contain a hole? Unlike `has_hole`, this
 * skips nested sub-proofs: the stepper shows a hole in a case body as its
 * own "…" row, but a hole in an argument (an induction pattern or
 * scrutinee, a forall binder, a focus's selector, a fact's name) has no
 * other indicator. */
let rec args_have_hole = (p: t): bool => {
  module M = {
    exception Found_hole;
  };
  let is_exp_hole = (e: Exp.t) =>
    switch (Exp.term_of(e)) {
    | EmptyHole
    | Invalid(_)
    | MultiHole(_) => true
    | _ => false
    };
  let is_pat_hole = (p: Pat.t) =>
    switch (Pat.term_of(p)) {
    | EmptyHole
    | Invalid(_)
    | MultiHole(_) => true
    | _ => false
    };
  let raise_on_hole = (is_hole, cont, tm) =>
    is_hole(tm) ? raise(M.Found_hole) : cont(tm);
  let exp = (e: Exp.t): bool =>
    switch (
      Exp.map_term(
        ~f_exp=raise_on_hole(is_exp_hole),
        ~f_pat=raise_on_hole(is_pat_hole),
        e,
      )
    ) {
    | _ => false
    | exception M.Found_hole => true
    };
  let pat = (p: Pat.t): bool =>
    switch (Pat.map_term(~f_pat=raise_on_hole(is_pat_hole), p)) {
    | _ => false
    | exception M.Found_hole => true
    };
  let name = (x: Hyp.t): bool => Option.is_none(Hyp.name(x));
  let inst = (inst: option((Exp.t, Exp.t))): bool =>
    switch (inst) {
    | None => false
    | Some((v, i)) => exp(v) || exp(i)
    };
  switch (p.term) {
  | EmptyHole
  | Invalid(_)
  | MultiHole(_)
  | Seq(_, _) => false
  | Parens(p) => args_have_hole(p)
  | AxiomStep({equality, instantiation, direction: _}) =>
    exp(equality) || inst(instantiation)
  | AlgebriteStep(e) => exp(e)
  | EvalStep
  | Evaluate => false
  | Focus({selector, _}) => exp(selector)
  | Cases(scrut, cases) =>
    exp(scrut) || List.exists(~f=((case_pat, _)) => pat(case_pat), cases)
  | Induction(scrut, cases) =>
    exp(scrut) || List.exists(~f=((case_pat, _)) => pat(case_pat), cases)
  | Forall(x, _) => pat(x)
  | Assume(e, x, _) => exp(e) || name(x)
  | Alias(x, e, _) => name(x) || exp(e)
  | Obtain(x, h, e, _) => pat(x) || name(h) || exp(e)
  | Generalize(e, _)
  | Witness(e, _) => exp(e)
  /* A have's subproof is a nested proof and reports its own holes. */
  | Have(e, x, _, _) => exp(e) || name(x)
  | Revert(e, i, _) => exp(e) || inst(i)
  };
};
