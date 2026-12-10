let subtree_of:
  (
    ~info: Language.Statics.Info.t,
    ~orig_info_map: Language.Id.Map.t(Language.Statics.Info.t),
    ~of_pat: bool,
    ~of_def: bool,
    ~of_body: bool
  ) =>
  Language.Statics.Map.t;
let get_refs_to:
  (Language.Statics.Info.t, Language.Id.Map.t(Language.Statics.Info.t)) =>
  Language.CoCtx.t;
let var_names_of_pat:
  Language.Grammar.pat_t(Language.IdTagged.IdTag.t) => list(string);
let get_refs_to_after_pattern_edit:
  (
    ~pre_edit_let_info: Language.Statics.Info.t,
    ~post_edit_let_info: Language.Statics.Info.t,
    Language.Id.Map.t(Language.Statics.Info.t)
  ) =>
  Language.CoCtx.t;
let get_var_names_from_pat: Language.Statics.Info.t => list(string);
let name_occurs_within:
  (
    ~root_id: Language.Id.t,
    ~info_map: Language.Id.Map.t(Language.Statics.Info.t),
    string
  ) =>
  bool;
let update_use_sites_of_var:
  (Zipper.t, Language.CoCtx.t, string, string) => Zipper.t;
let update_use_sites_of_pat:
  (
    ~z: Zipper.t,
    ~co_ctx: Language.CoCtx.t,
    ~old_names: list(string),
    ~new_names: list(string)
  ) =>
  Zipper.t;
