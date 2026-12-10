let set_pending_probe: (list(Language.Id.t), Zipper.t) => Zipper.t;
let auto_focus: Zipper.t => bool;
let has_probe: (Language.Id.t, Zipper.t) => bool;
let promote_to_manual: (Language.Id.t, Zipper.t) => Zipper.t;
let maybe_rm_pin: (list(Language.Id.t), Zipper.t) => Zipper.t;
let has_no_probes: Zipper.t => bool;
let maybe_reset_cursor: Zipper.t => Zipper.t;
let rm_multi:
  (
    ~drill: bool=?,
    ~reset: bool=?,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    Language.Id.t,
    Zipper.t
  ) =>
  Zipper.t;
let rm_manual: (list(Language.Id.t), Zipper.t) => Zipper.t;
let remove_colliding_probes: (~syntax: CachedSyntax.t, Zipper.t) => Zipper.t;
let add_manual_targets:
  (~syntax: CachedSyntax.t, list(Language.Id.t), Zipper.t) => Zipper.t;
let add_manual:
  (~syntax: CachedSyntax.t, Language.Id.t, Language.Statics.Map.t, Zipper.t) =>
  Zipper.t;
let toggle_manual:
  (
    ~syntax: CachedSyntax.t,
    Language.Id.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
let add_suppression: (list(Language.Id.t), Zipper.t) => Zipper.t;
let rm_suppression: (list(Language.Id.t), Zipper.t) => Zipper.t;
let add_ids_from_multi_term:
  (~syntax: CachedSyntax.t, ~info_map: Language.Statics.Map.t, Zipper.t) =>
  Zipper.t;
let add_multi:
  (
    Language.Id.t,
    ~drill: bool=?,
    ~set_pending_cursor: bool=?,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
let toggle_multi:
  (~syntax: CachedSyntax.t, Language.Id.t, Language.Statics.Map.t, Zipper.t) =>
  Zipper.t;
let is_definition_form: (Language.Id.t, Language.Statics.Map.t) => bool;
let toggle_probe:
  (
    ~syntax: CachedSyntax.t,
    Language.Id.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
let function_sugar_param_anchors:
  (Language.Statics.Map.t, Language.Id.t) => list(Language.Id.t);
let step_into_call_stack:
  (
    ~syntax: CachedSyntax.t,
    ~call_stack: Language.CallStack.t,
    ~frame: Language.CallStack.frame,
    Language.Statics.Map.t,
    Zipper.t
  ) =>
  option(Zipper.t);
let can_statics: (Language.Id.t, Language.Statics.Map.t) => bool;
let toggle_statics:
  (~syntax: CachedSyntax.t, Language.Id.t, Language.Statics.Map.t, Zipper.t) =>
  Zipper.t;
let place_statics_at:
  (~syntax: CachedSyntax.t, Language.Id.t, Language.Statics.Map.t, Zipper.t) =>
  Zipper.t;
let remove_statics_at:
  (Language.Id.t, Language.Statics.Map.t, Zipper.t) => Zipper.t;
let go:
  (
    ~statics: CachedStatics.t,
    ~syntax: CachedSyntax.t,
    Action.probe,
    Zipper.t
  ) =>
  Zipper.t;
let refractor_kind: (Language.Id.t, Zipper.t) => option(ProjectorCore.Kind.t);
let can_probe: (Language.Id.t, Language.Statics.Map.t) => bool;
