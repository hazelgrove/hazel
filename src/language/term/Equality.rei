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
  sums_as_maps: bool,
  ignore_function_names: bool,
  ignore_explicit_unlabelling: bool,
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
let annotation_trace: Any.t => list(IdTagged.annotation_entry);
let with_annotations: equality => equality;
/* As with_annotations(equality(settings)).exp, but keeping what it finds:
   comparing two expressions, and then parts of them with one another, compares
   each part once. It holds on to all it has compared, so make one for each
   batch of comparisons that overlap. Raises on settings under which an answer
   depends on where the expressions occur, such as alpha-equivalence. */
let exp_with_annotations_remembering: (settings, Exp.t, Exp.t) => bool;
/* The same for types, but only for whole types compared again, not for parts
   of them. */
let typ_with_annotations_remembering: (settings, Typ.t, Typ.t) => bool;
let syntactic_with_annotations: equality;
let semantic_with_annotations: equality;
