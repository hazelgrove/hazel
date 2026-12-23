/* Reduction refactorings: beta, eta, case/if, unfold, evaluate-in-place. */
let eta_reducible: Language.Exp.t => option(Language.Exp.t);
let eta_reduce_impl: RefactorBase.impl;
let eta_expand_impl: RefactorBase.impl;
let is_value_literal: Language.Exp.t => bool;
let evaluate_in_place_impl: RefactorBase.impl;
let beta_parts:
  Language.Exp.t => option((Language.Pat.t, Language.Exp.t, Language.Exp.t));
let hit_beta: (Id.t, Language.Exp.t) => bool;
let ap_to_let_impl: RefactorBase.impl;
let unfold_site:
  (~info_map: Language.Statics.Map.t, ~target: Id.t, Language.Exp.t) =>
  option(Id.t);
let unfold_call_impl: RefactorBase.impl;
let lit_bool: Language.Exp.t => option(bool);
type pat_match =
  | Matched(list((Language.Pat.t, Language.Exp.t)))
  | NoMatch
  | Unknown;
let match_value: (Language.Pat.t, Language.Exp.t) => pat_match;
let pick_arm:
  (Language.Exp.t, list((Language.Pat.t, Language.Exp.t))) =>
  option((list((Language.Pat.t, Language.Exp.t)), Language.Exp.t));
let reduce_if_impl: RefactorBase.impl;
let bind_arm_impl: RefactorBase.impl;
let reduce_case_impl: RefactorBase.impl;
let split_let_impl: RefactorBase.impl;
let beta_reduce_impl: RefactorBase.impl;
