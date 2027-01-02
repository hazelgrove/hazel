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
  ignore_list_types: bool,
  sums_as_maps: bool,
  ignore_function_names: bool,
  ignore_explicit_unlabelling: bool,
  /* Compare a type application with deferred slots (`T(String, _)`) as
     the type function it is (`abs d -> T(String, d)`). Only meaningful
     with [type_alpha]. */
  expand_deferred_type_args: bool,
  closures_by_id: bool,
  ignore_filters: bool,
  compare_annotations: bool,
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
let ignoring_ascriptions_settings: settings;
let ignoring_ascriptions: equality;
/* Whether two equal terms are also shown alike, by the same lexemes and the
   same names of types. */
let same_annotations: (Any.t, Any.t) => bool;
let with_annotations: equality => equality;
let syntactic_with_annotations: equality;
/* The same, but each pair of expressions, types or module tails is compared
   only once, also as parts of others. Make one for each batch of overlapping
   comparisons, as it holds on to its answers. */
let syntactic_with_annotations_remembering: unit => equality;
/* Also distinguish sites recorded in the result. Use the same comparison
   when deciding to run a cell and when reusing parts of its evaluation.
   Set [remember] only for the lifetime of one evaluation. Pass its
   [targets] when comparing subtrees. The page already compares the
   full target maps when deciding whether to run the cell. */
let for_evaluation:
  (~remember: bool, ~targets: Util.Id.Map.t('a)=?, unit) => equality;
let semantic_with_annotations: equality;
/* Whether the type is a sum written with a plus before its first entry. */
let has_leading_plus: Typ.t => bool;
