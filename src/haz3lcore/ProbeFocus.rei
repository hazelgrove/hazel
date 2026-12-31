let resolve_pending_probe_cursor:
  (
    ~dynamics: Language.Dynamics.Map.t,
    ~syntax: CachedSyntax.t,
    ~info_map: PageStatics.t,
    Zipper.t
  ) =>
  Zipper.t;
let drop_dead_pin: (~dynamics: Language.Dynamics.Map.t, Zipper.t) => Zipper.t;
let editor_effects:
  (
    ~is_edited: bool,
    ~syntax: CachedSyntax.t,
    ~info_map: PageStatics.t,
    ~dynamics: Language.Dynamics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
