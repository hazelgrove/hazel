module Exp = TermBase.Exp;
module Pat = TermBase.Pat;
module Typ = TermBase.Typ;
module TPat = TermBase.TPat;
module Rul = TermBase.Rul;
module Any = TermBase.Any;
type equality = {
  exp: (Exp.t, Exp.t) => bool,
  pat: (Pat.t, Pat.t) => bool,
  typ: (Typ.t, Typ.t) => bool,
  tpat: (TPat.t, TPat.t) => bool,
  rul: (Rul.t, Rul.t) => bool,
  mod_: (TermBase.Mod.t, TermBase.Mod.t) => bool,
  sig_: (TermBase.Sig.t, TermBase.Sig.t) => bool,
  mpat: (TermBase.MPat.t, TermBase.MPat.t) => bool,
  any: (Any.t, Any.t) => bool,
};
module Alphas: {
  type t('a) = list(('a, 'a));
  let singleton: ('a, 'b) => list(('a, 'b));
  let empty: t('a);
  type is_equiv =
    | Free
    | Equiv
    | NotEquiv;
  let are_alpha_equiv: (~equal: ('a, 'a) => bool, 'a, 'a, t('a)) => is_equiv;
  let combine: (t('a), t('a)) => t('a);
};
type settings = {
  type_alpha: bool,
  exp_alpha: bool,
  ignore_parens: bool,
  ignore_projectors: bool,
  ignore_ascriptions: bool,
  ignore_dynamic_errors: bool,
  ignore_function_types: bool,
  ignore_constructor_types: bool,
  ignore_function_names: bool,
  ignore_explicit_unlabelling: bool,
  /* Compare a type application with deferred slots (`T(String, _)`) as
     the type function it is (`abs d -> T(String, d)`). Only meaningful
     with [type_alpha]. */
  expand_deferred_type_args: bool,
  closures_by_id: bool,
  ignore_filters: bool,
  ignore_unknown_provenance: bool,
  use_expr_wildcards: option((Environment.t(Exp.t), Exp.t) => bool),
  ignore_fixpoints: bool,
  free_var_handler: option((Alphas.t(string), string, Exp.t) => bool),
  env1: option(Environment.t(Exp.t)),
  env2: option(Environment.t(Exp.t)),
};
let equality: settings => equality;
let syntactic_settings: settings;
let syntactic: equality;
let semantic_settings: settings;
let semantic: equality;
let ignoring_ascriptions: equality;
/* Without [f_typ], a type is listed at each place it is in, however often: two
   terms are compared by [same_annotations]. */
let annotation_trace:
  (~f_typ: (Typ.t => Typ.t, Typ.t) => Typ.t=?, Any.t) =>
  list(IdTagged.annotation_entry);
/* For two that are equal but for their annotations: whether they have the same
   [annotation_trace]. */
let same_annotations: (Any.t, Any.t) => bool;
/* IdTagged.IdTag.equal_with_names, each pair of objects once. */
let same_with_names: (unit, Typ.t, Typ.t) => bool;
let with_annotations: equality => equality;
let syntactic_with_annotations: equality;
let semantic_with_annotations: equality;
