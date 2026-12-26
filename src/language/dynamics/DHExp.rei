include (module type of {
  include Exp;
});
let term_of: t => term;
let fast_copy: (Util.Id.t, t) => t;
let mk: (list(Util.Id.t), Grammar.exp_term(IdTagged.IdTag.t)) => t;
let strip_ascriptions: Grammar.exp_t(IdTagged.IdTag.t) => TermBase.Exp.t;
let assign_name_if_none: (t, option(Var.t)) => t;
/* Capture-avoiding substitution of a type for a single binder, including in
   the types stored on constructors; with [~into_closures], also in the values
   closures hold in their environments. */
let ty_subst: (~into_closures: bool, Typ.t, TPat.t, t) => t;
/* Substitute each type for its binder, simultaneously (as
   Typ.subst_many); the lists must have the same length. */
let ty_subst_many: (~into_closures: bool, list(Typ.t), list(TPat.t), t) => t;
/* The binders of [tpat] paired with the type arguments of `e@<tau>`: one
   each from a `TypTuple` of matching length, or `tau` itself for a single
   binder; on an arity mismatch the binders are taken at unknown. */
let type_args: (TPat.t, Typ.t) => (list(TPat.t), list(Typ.t));
let unknown_arguments: TPat.t => list(Typ.t);
/* A constructor's type as a value at unknown type arguments. */
let value_type: Typ.t => Typ.t;
let constructor_type: t => option(Typ.t);
let ty_comparable:
  (Grammar.exp_t(IdTagged.IdTag.t), Grammar.exp_t(IdTagged.IdTag.t)) => bool;
let poly_equal: (t, t) => option(bool);

/* The module [rest], or what is left of it if it is stuck, with [items] before
   its own (Mod.in_front). */
let with_items_in_front: (list(Mod.t), t) => t;
