let set_pending_probe: (list(Language.Id.t), Zipper.t) => Zipper.t;
let auto_focus: Zipper.t => bool;
let has_probe: (Language.Id.t, Zipper.t) => bool;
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
let move_probes_to_values:
  (~info_map: Language.Statics.Map.t, Zipper.t) => Zipper.t;
let remove_colliding_probes: (~syntax: CachedSyntax.t, Zipper.t) => Zipper.t;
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
/* Exempt terms from auto-probing. */
let add_suppression: (list(Language.Id.t), Zipper.t) => Zipper.t;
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
let is_definition_form: (Language.Id.t, Language.Statics.Map.t) => bool;
let function_sugar_param_anchors:
  (Language.Statics.Map.t, Language.Id.t) => list(Language.Id.t);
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
let statics_probes: (Id.t, Zipper.t) => option(list(TypeProj.probe));
let put_statics: (Id.t, list(TypeProj.probe), Zipper.t) => Zipper.t;
let statics_side_shown: (Id.t, Action.statics_side, Refractors.t) => bool;
let remove_dynamic_type: (Id.t, Zipper.t) => Zipper.t;
let set_statics:
  (
    list(
      (
        Id.t,
        Language.Slicer.side,
        option((bool, list(Language.TypFold.t))),
      ),
    ),
    Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
