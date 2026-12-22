let resolve_pending_probe_cursor:
  (
    ~dynamics: Language.Dynamics.Map.t,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
let drop_dead_pin: (~dynamics: Language.Dynamics.Map.t, Zipper.t) => Zipper.t;
/* How much of an evaluation the dynamics cover. */
[@deriving show({ with_path: false })]
type progress =
  | Partial
  | Stopped
  | Complete;
let editor_effects:
  (
    ~is_edited: bool,
    ~progress: progress,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    ~dynamics: Language.Dynamics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
