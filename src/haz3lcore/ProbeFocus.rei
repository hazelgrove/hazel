let clear_pending_probe_cursor: Zipper.t => Zipper.t;
/* Whether a focus request is pending that this run settles. */
let request_due: (~run: Language.Dynamics.run, Zipper.t) => bool;
let resolve_pending_probe_cursor:
  (
    ~run: Language.Dynamics.run,
    ~dynamics: Language.Dynamics.Map.t,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
/* Drops a focus whose call has no sample in a finished run, and resolves
   focus requests; neither in an edit's own pass, or while the run is
   Unsettled, when the dynamics are not the current program's. */
let settle:
  (
    ~is_edited: bool,
    ~run: Language.Dynamics.run,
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
    ~run: Language.Dynamics.run,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    ~dynamics: Language.Dynamics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
