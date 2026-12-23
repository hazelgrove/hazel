/* Movement refactorings: hoist/sink, swaps, merges, and parameter edits. */
let bool_pat: Language.Pat.t => option(bool);
let if_to_case_impl: RefactorBase.impl;
let case_to_if_impl: RefactorBase.impl;
let if_of_branch: (~target: Id.t, Language.Exp.t) => option(Language.Exp.t);
let negate_if_impl: RefactorBase.impl;
let match_witness:
  (~info_map: Language.Statics.Map.t, Language.Exp.t) =>
  option(Language.Pat.t);
let next_arm:
  (~info_map: Language.Statics.Map.t, Language.Exp.t) =>
  option(Language.Pat.t);
let add_case_arm_impl: RefactorBase.impl;
let param_paren: Language.Exp.t => option(Language.Pat.t);
let hit_add_param: (Id.t, Language.Exp.t) => bool;
let add_param_rewrite:
  (~program: Language.Exp.t, Language.Exp.t) =>
  option((Language.Exp.t, Id.t));
let add_param_impl: RefactorBase.impl;
let hoist_step:
  (~fixup: bool, list(Language.Exp.t)) =>
  option((Language.Exp.t, Language.Exp.t, Id.t));
let sink_step:
  (~fixup: bool, Language.Exp.t) => option((Language.Exp.t, Id.t));
let merge_site_up:
  (~info_map: Language.Statics.Map.t, ~target: Id.t, Language.Exp.t) =>
  option((Language.Exp.t, Language.Exp.t));
let merge_site_down:
  (~info_map: Language.Statics.Map.t, ~target: Id.t, Language.Exp.t) =>
  option(Language.Exp.t);
let merge_up_impl: RefactorBase.impl;
let merge_down_impl: RefactorBase.impl;
let hoist_let_impl: RefactorBase.impl;
let sink_let_impl: RefactorBase.impl;
type carry_site =
  | CarrySwap(Language.Exp.t, list(Language.Exp.t))
  | CarryExit(list(Language.Exp.t));
let hoist_carry_site: (~target: Id.t, Language.Exp.t) => option(carry_site);
let hoist_carry_impl: RefactorBase.impl;
let sink_carry_site:
  (~target: Id.t, Language.Exp.t) =>
  option((list(Language.Exp.t), Language.Exp.t));
let sink_carry_impl: RefactorBase.impl;
let wildcard_expansion:
  (~info_map: Language.Statics.Map.t, ~target: Id.t, Language.Exp.t) =>
  option((int, list((string, bool))));
let expand_wildcard_impl: RefactorBase.impl;
let swap_params_rewrite:
  (~fixup: bool, int, Language.Exp.t) => option((Language.Exp.t, Id.t));
let swap_param_names: Language.Exp.t => list(string);
let param_items: Language.Exp.t => list(Language.Pat.t);
let swap_arms_rewrite:
  (
    ~info_map: Language.Statics.Map.t,
    ~fixup: bool,
    ~target: Id.t,
    int,
    Language.Exp.t
  ) =>
  option((Language.Exp.t, Id.t));
let arm_index_at: (Id.t, Language.Exp.t) => option(int);
let hit_arm: (Id.t, Language.Exp.t) => bool;
let tuple_pat_items: Language.Pat.t => list(Language.Pat.t);
let swap_tuple_pat_rewrite:
  (~fixup: bool, ~target: Id.t, int, Language.Exp.t) =>
  option((Language.Exp.t, Id.t));
let tuple_pat_index_at: (Id.t, Language.Exp.t) => option(int);
let hit_tuple_swap: (Id.t, Language.Exp.t) => bool;
let swap_tuple_pat_impl: int => RefactorBase.impl;
let split_component_site:
  (~target: Id.t, Language.Exp.t) => option((Language.Exp.t, int));
let split_component_rewrite:
  (~program: Language.Exp.t, Language.Exp.t, int) =>
  option((Language.Exp.t, Id.t));
let split_component_impl: RefactorBase.impl;
let join_site:
  (~target: Id.t, Language.Exp.t) => option((Language.Exp.t, Language.Exp.t));
let join_let_impl: RefactorBase.impl;
let swap_arms_impl: int => RefactorBase.impl;
let hit_param: (Id.t, Language.Exp.t) => bool;
let swap_site:
  (~info_map: Language.Statics.Map.t, ~target: Id.t, Language.Exp.t) =>
  option((Language.Exp.t, option(int)));
let swap_params_impl: int => RefactorBase.impl;
let remove_param_target: (~target: Id.t, Language.Exp.t) => option(Id.t);
let remove_param_rewrite:
  (~target: Id.t, Language.Exp.t) => option((Language.Exp.t, Id.t));
let remove_param_impl: RefactorBase.impl;
