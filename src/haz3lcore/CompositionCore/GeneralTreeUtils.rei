let subtree_of:
  (
    ~info: Language.Statics.Info.t,
    ~orig_info_map: Language.Id.Map.t(Language.Statics.Info.t),
    ~of_pat: bool,
    ~of_def: bool,
    ~of_body: bool
  ) =>
  Language.Statics.Map.t;
let pattern_bindings: Language.Statics.Info.t => Language.Binding.s;
let names_module: Language.Statics.Info.t => bool;
let name_occurs_within:
  (
    ~is_module: bool,
    ~root_id: Language.Id.t,
    ~info_map: Language.Id.Map.t(Language.Statics.Info.t),
    string
  ) =>
  bool;
let update_use_sites_of_pat:
  (
    ~z: Zipper.t,
    ~info_map: Language.Statics.Map.t,
    ~old_bindings: Language.Binding.s,
    ~new_names: list(string)
  ) =>
  Zipper.t;
