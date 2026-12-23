/* Request that the sample focus move to the first of these probes that gets
   samples; by default an explicit request. An automatic one is dropped under a
   pin or while an explicit one waits, and otherwise joins one that waits, with
   its probes last, unless it is to ~replace it. */
let set_pending_probe:
  (
    ~kind: Refractors.request_kind=?,
    ~replace: bool=?,
    list(Language.Id.t),
    Zipper.t
  ) =>
  Zipper.t;
/* Not under a pin. */
let auto_focus: Zipper.t => bool;
/* The probed line that the caret is on, probed by hand or by Auto Probe. */
let caret_line: (~syntax: CachedSyntax.t, Zipper.t) => option(Language.Id.t);
let has_probe: (Language.Id.t, Zipper.t) => bool;
let maybe_reset_cursor: Zipper.t => Zipper.t;
/* Applies a change of the probes that the user makes, or an edit that puts two
   on one line, and ends the pin if that removes the probe of the pinned call.
   The functions below that change probes leave this to their caller; `go` does
   it. */
let changing_probes:
  (
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t => Zipper.t,
    Zipper.t
  ) =>
  Zipper.t;
let rm_multi:
  (
    ~drill: bool=?,
    ~info_map: Language.Statics.Map.t,
    Language.Id.t,
    Zipper.t
  ) =>
  Zipper.t;
let rm_manual: (list(Language.Id.t), Zipper.t) => Zipper.t;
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
/* The Auto Probe lines not there before join an automatic request that
   waits. */
let new_lines_join_request:
  (
    ~syntax: CachedSyntax.t,
    ~before: Language.Id.Map.t(Refractors.entry),
    Zipper.t
  ) =>
  Zipper.t;
let add_multi:
  (
    Language.Id.t,
    ~drill: bool=?,
    ~set_pending_cursor: bool=?,
    ~kind: Refractors.request_kind=?,
    ~syntax: CachedSyntax.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
/* The toggle at a term, whatever kind of probe it has now. */
let toggle_probe:
  (
    ~syntax: CachedSyntax.t,
    Language.Id.t,
    ~info_map: Language.Statics.Map.t,
    Zipper.t
  ) =>
  Zipper.t;
let is_definition_form: (Language.Id.t, Language.Statics.Map.t) => bool;
let function_sugar_param_anchors:
  (Language.Statics.Map.t, Language.Id.t) => list(Language.Id.t);
let can_statics: (Language.Id.t, Language.Statics.Map.t) => bool;
let toggle_statics:
  (Language.Id.t, Language.Statics.Map.t, Zipper.t) => Zipper.t;
let place_statics_at:
  (Language.Id.t, Language.Statics.Map.t, Zipper.t) => Zipper.t;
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
