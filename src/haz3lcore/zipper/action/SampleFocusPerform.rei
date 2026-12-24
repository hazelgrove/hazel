let update:
  (Zipper.t, Language.Sample.Focus.t => Language.Sample.Focus.t) => Zipper.t;
let clear_pending_probe_cursor: Zipper.t => Zipper.t;
/* The probes that take samples, placed by the user or by Auto Probe. */
let probes: Zipper.t => list(Language.Id.t);
let has_probe: (Language.Id.t, Zipper.t) => bool;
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
/* As update, for a move of the focus by hand, which ends a request to move
   it. */
let move_by_hand:
  (Zipper.t, Language.Sample.Focus.t => Language.Sample.Focus.t) => Zipper.t;
let update_pinned_call:
  (Zipper.t, option(list(Util.Id.t)) => option(list(Util.Id.t))) =>
  Zipper.t;
let capture: (Zipper.t, Language.Sample.Capture.t) => Zipper.t;
/* Move the focus along the bar; the clicked line and the calls beyond stay
   remembered. */
let move_to: (Zipper.t, list(Util.Id.t)) => Zipper.t;
/* The focus on the pinned call, with nothing remembered; as after Step into. */
let focus_on_pinned: list(Util.Id.t) => Language.Sample.Focus.t;
/* The focus is on nothing any more: it goes to the pinned call, or there is
   none. */
let lose_focus: Zipper.t => Zipper.t;
/* The clicked line has no probe any more. If there is no call either, the focus
   is lost, and the caret's line requests a new one. */
let forget_line: Zipper.t => Zipper.t;
let toggle_pin_call: (Zipper.t, list(Util.Id.t)) => Zipper.t;
let reset: Zipper.t => Zipper.t;
let go: (Zipper.t, Action.sample_focus) => Zipper.t;
/* Probes have moved to other terms: the focus and a request that waits go along. */
let move_probes: (~f: Language.Id.t => Language.Id.t, Zipper.t) => Zipper.t;
