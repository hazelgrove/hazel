let resolve_pending_focus:
  (~dynamics: Language.Dynamics.Map.t, Zipper.t) => Zipper.t;
let cursor_is_aligned_uncached:
  (~dynamics: Language.Dynamics.Map.t, Zipper.t) => bool;
let cia_key:
  ref(
    option(
      (
        Language.Dynamics.Map.t,
        Language.Id.Map.t(Refractors.entry),
        list((Language.Id.t, Refractors.entry)),
        Language.Sample.Focus.t,
        bool,
      ),
    ),
  );
let cursor_is_aligned: (~dynamics: Language.Dynamics.Map.t, Zipper.t) => bool;
let caret_nearest_ephemeral:
  (~syntax: CachedSyntax.t, Zipper.t) => option(Language.Id.t);
let resolve_pending_probe_cursor:
  (
    ~dynamics: Language.Dynamics.Map.t,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
let align_to_indicated_probe:
  (~is_edited: bool, ~syntax: CachedSyntax.t, Zipper.t) => Zipper.t;
let drop_dead_pin: (~dynamics: Language.Dynamics.Map.t, Zipper.t) => Zipper.t;
let editor_effects:
  (
    ~is_edited: bool,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    ~dynamics: Language.Dynamics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
