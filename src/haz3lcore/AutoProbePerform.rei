let toplevel_def_body_id:
  (~statics: Language.Statics.Map.t, ~id: Language.Id.t) =>
  option(Language.Id.t);
let clear_autoprobe:
  (~syntax: CachedSyntax.t, ~info_map: Language.Statics.Map.t, Zipper.t) =>
  Zipper.t;
let current_toplevel_def:
  (Language.Statics.Map.t, Zipper.t) => option(Language.Id.t);
let program_root_id: CachedSyntax.t => option(Language.Id.t);
let update_autoprobe:
  (
    ~mode: AutoProbe.t,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    /* whether the sample focus is on this line */
    ~has_focus: Language.Id.t => bool,
    Zipper.t
  ) =>
  Zipper.t;

let tail_id: CachedSyntax.t => option(Id.t);
let update_tail:
  (
    ~on: bool,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
