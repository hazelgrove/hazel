let subtree_of:
  (
    ~info: Language.Statics.Info.t,
    ~orig_info_map: Language.Id.Map.t(Language.Statics.Info.t),
    ~of_pat: bool,
    ~of_def: bool,
    ~of_body: bool
  ) =>
  Language.Statics.Map.t;
