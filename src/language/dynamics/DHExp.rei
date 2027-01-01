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
let instantiate_type: (TPat.t, Typ.t, Typ.t) => Typ.t;
let constructor_type: t => option(Typ.t);
/* on_group receives the size of each group whose common type is computed. */
let ty_comparable: (~on_group: int => unit=?, t, t) => bool;
let poly_equal: (t, t) => option(bool);
