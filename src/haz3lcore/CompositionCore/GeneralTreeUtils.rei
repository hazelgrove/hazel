let subtree_of:
  (
    ~info: Language.Statics.Info.t,
    ~orig_info_map: Language.Id.Map.t(Language.Statics.Info.t),
    ~of_pat: bool,
    ~of_def: bool,
    ~of_body: bool
  ) =>
  Language.Statics.Map.t;
let get_refs_to_after_pattern_edit:
  (
    ~pre_edit_let_info: Language.Statics.Info.t,
    ~post_edit_let_info: Language.Statics.Info.t,
    Language.Id.Map.t(Language.Statics.Info.t)
  ) =>
  Util.VarMap.t_(list(Language.CoCtx.entry));
let get_var_names_from_pat: Language.Statics.Info.t => list(string);
let name_occurs_within:
  (
    ~root_id: Language.Id.t,
    ~info_map: Language.Id.Map.t(Language.Statics.Info.t),
    string
  ) =>
  bool;
let update_use_sites_of_pat:
  (
    ~z: Zipper.t,
    ~uses: Util.VarMap.t_(list(Language.CoCtx.entry)),
    ~old_names: list(string),
    ~new_names: list(string)
  ) =>
  Zipper.t;
