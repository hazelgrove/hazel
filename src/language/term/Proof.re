[@deriving (show({with_path: false}), sexp, yojson, enumerate, eq)]
type cls =
  | Invalid
  | EmptyHole
  | MultiHole
  | Seq
  | AxiomStep
  | EvalStep
  | Focus
  | Forall
  | Parens;

include TermBase.Proof;

let fresh: term => t = IdTagged.fresh;

let rep_id: t => Id.t = IdTagged.rep_id;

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
  | Forall(_, _) => Forall
  | EvalStep => EvalStep
  | Focus(_) => Focus;

/* The docs panel's title for a step: what the user types for it. */
let show_cls: cls => string =
  fun
  | Invalid => "Invalid proof"
  | MultiHole => "Broken proof"
  | EmptyHole => "? (unfinished proof)"
  | Seq => "; (one step, then the next)"
  | AxiomStep => "rewrite"
  | Forall => "forall"
  | Parens => "Parenthesized proof"
  | EvalStep => "step"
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
  | EvalStep => []
  | Seq(p1, p2) => [p1, p2]
  | Focus({body, _})
  | Parens(body)
  | Forall(_, body) => [body]
  };

/* Is any step of this proof a hole? Holes in a step's arguments don't
 * count. */
let rec has_hole = (p: t): bool =>
  switch (p.term) {
  | EmptyHole
  | Invalid(_)
  | MultiHole(_) => true
  | Seq(_)
  | Parens(_)
  | AxiomStep(_)
  | EvalStep
  | Focus(_)
  | Forall(_) => List.exists(~f=has_hole, children(p))
  };
