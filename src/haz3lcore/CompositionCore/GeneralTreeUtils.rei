let is_module_member: Language.Statics.Info.t => bool;
let subtree_of:
  (
    ~info: Language.Statics.Info.t,
    ~orig_info_map: Language.Id.Map.t(Language.Statics.Info.t),
    ~target: Action.Structural.target,
    ~initial_info_map: Language.Statics.Map.t,
    ~before: Language.Statics.Info.t
  ) =>
  Language.Statics.Map.t;
