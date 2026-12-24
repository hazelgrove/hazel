include (module type of {
  include Exp;
});
let term_of: t => term;
let fast_copy: (Util.Id.t, t) => t;
let mk: (list(Util.Id.t), Grammar.exp_term(IdTagged.IdTag.t)) => t;
/* The value under any parentheses, closures, filters, casts and
   projectors around it. */
let strip_value_wrappers: t => t;
let strip_ascriptions: Grammar.exp_t(IdTagged.IdTag.t) => TermBase.Exp.t;
let assign_name_if_none: (t, option(Var.t)) => t;
let ty_subst: (Typ.t, TPat.t, t) => t;
let ty_comparable:
  (Grammar.exp_t(IdTagged.IdTag.t), Grammar.exp_t(IdTagged.IdTag.t)) => bool;
let poly_equal: (t, t) => option(bool);
