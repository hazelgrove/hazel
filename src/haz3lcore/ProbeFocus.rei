let clear_pending_probe_cursor: Zipper.t => Zipper.t;
let resolve_pending_probe_cursor:
  (
    ~dynamics: Language.Dynamics.Map.t,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
/* resolve_pending_probe_cursor, unless the dynamics are not the current
   program's: in an edit's own pass, or while `dynamics_current` is false.
   The request then waits for a later pass. */
let resolve_when_current:
  (
    ~is_edited: bool,
    ~dynamics_current: bool,
    ~dynamics: Language.Dynamics.Map.t,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
let drop_dead_pin: (~dynamics: Language.Dynamics.Map.t, Zipper.t) => Zipper.t;
let editor_effects:
  (
    ~is_edited: bool,
    ~dynamics_current: bool,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    ~dynamics: Language.Dynamics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
