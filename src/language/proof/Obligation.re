open Util;

/* The sequent-shaped proof obligations incurred by proof steps.
 *
 * An obligation is a sequent: a local context (the bindings visible at the
 * obligation site — obligations raised inside induction cases mention
 * case-local binders) plus a boolean goal. Obligations are *computed* by
 * the checker on every pass and recorded in the ProofMap entry of the step
 * that incurred them; they are never stored in program text.
 *
 * `discharge` records what discharged the obligation, if anything. */

[@deriving (show({with_path: false}), sexp, yojson)]
type discharge =
  /* Discharged by syntactic lookup of an in-scope fact (case_eq,
   * hypothesis), identified by the fact's id. */
  | Remote(Id.t)
  /* The goal was closed and evaluated to `true`, so the stepper can
   * replay it. */
  | Evaluated
  | Pending;

/* Why a step incurs the obligation. */
[@deriving (show({with_path: false}), sexp, yojson)]
type kind =
  /* A domain condition of a partial primitive in a term the step needs
   * standard: a divisor is nonzero, an exponent is nonnegative
   * (DomainConditions). */
  | Definedness
  /* A cited rule's assumption, `A` of `A ==> …`, as the match
   * instantiated it; or a premise of `have`'s cut rule. */
  | Premise
  /* A cited theorem whose proof isn't finished: the step rests on its
   * statement. */
  | Citation
  /* `!!e` for a term the step needs to be standard (a cited rule's
   * instantiation, a split's scrutinee) that the standardness routine
   * can't reduce to conditions. */
  | Standardness;

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  /* The proof step that incurred the obligation. */
  origin: Id.t,
  kind,
  /* The bindings visible at the obligation site. */
  bindings: list(Ctx.entry),
  /* As written: it names the program's definitions. */
  goal: Exp.t,
  discharge,
};

/* For a `Remote` discharge, the covering fact's name and statement,
 * found by id among the obligation's own bindings (`Ctx.TheoremEntry`s).
 * `None` for any other discharge, or if the id is not among the
 * bindings. */
let remote_fact = (ob: t): option((Var.t, Exp.t)) =>
  switch (ob.discharge) {
  | Remote(fact_id) =>
    ob.bindings
    |> List.find_map(~f=(e: Ctx.entry) =>
         switch (e) {
         | TheoremEntry({id, name, prop: Some(fact), _})
             when Id.compare(id, fact_id) == 0 =>
           Some((name, fact))
         | TheoremEntry(_)
         | VarEntry(_)
         | ConstructorEntry(_)
         | TVarEntry(_)
         | LivelitEntry(_) => None
         }
       )
  | Evaluated
  | Pending => None
  };

let is_pending = (ob: t): bool =>
  switch (ob.discharge) {
  | Pending => true
  | Remote(_)
  | Evaluated => false
  };
