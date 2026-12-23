/* Whether a focus request is pending that this run settles. */
let request_due: (~run: Language.Dynamics.run, Zipper.t) => bool;
/* Resolves focus requests and realigns a stale focus; neither while the run is
   Unsettled, when the dynamics are not the current program's. */
let settle:
  (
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
