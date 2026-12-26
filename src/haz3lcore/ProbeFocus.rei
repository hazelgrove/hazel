let shown_of:
  (~dynamics: Language.Dynamics.Map.t, Zipper.t) => Language.Shown.t;

/* Whether this run settles anything: a request that waits, the pin or the
   focus. */
let is_due:
  (
    ~run: Language.Dynamics.run,
    ~autoprobe_mode: AutoProbe.t,
    ~dynamics: Language.Dynamics.Map.t,
    ~syntax: CachedSyntax.t,
    ~info_map: PageStatics.t,
    Zipper.t
  ) =>
  bool;
let resolve_pending_probe_cursor:
  (
    ~run: Language.Dynamics.run,
    ~autoprobe_mode: AutoProbe.t,
    ~dynamics: Language.Dynamics.Map.t,
    ~info_map: PageStatics.t,
    Zipper.t
  ) =>
  Zipper.t;
/* Drops a pin whose call is not in these dynamics, which must be of a finished
   run that looked for it (see THE LIFE OF A PIN). */
let drop_dead_pin: (~dynamics: Language.Dynamics.Map.t, Zipper.t) => Zipper.t;
/* Auto Probe's lines, unless it is Off; then the pin, the focus and requests,
   each judged only by a run that can (THE LIFE OF ...). */
let editor_effects:
  (
    ~autoprobe_mode: AutoProbe.t,
    ~run: Language.Dynamics.run,
    ~syntax: CachedSyntax.t,
    ~info_map: PageStatics.t,
    ~dynamics: Language.Dynamics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
