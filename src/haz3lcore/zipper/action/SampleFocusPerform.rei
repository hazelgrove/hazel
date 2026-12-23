let update:
  (Zipper.t, Language.Sample.Focus.t => Language.Sample.Focus.t) => Zipper.t;
let update_pinned_call:
  (Zipper.t, option(Language.CallStack.t) => option(Language.CallStack.t)) =>
  Zipper.t;
let capture:
  (Zipper.t, Language.Sample.Capture.t, option(Util.Id.t)) => Zipper.t;
let toggle_pin_call:
  (Zipper.t, Language.CallStack.t, option(Language.Sample.Capture.t)) =>
  Zipper.t;
let reset: Zipper.t => Zipper.t;
let resolve_pending_focus:
  (Zipper.t, list(Language.Sample.t), Language.CallStack.t) => Zipper.t;
/* Give up the pending request to move the focus. */
let end_request: Zipper.t => Zipper.t;
/* The user's own changes to the focus; they end a pending request. */
let go: (Zipper.t, Action.sample_focus) => Zipper.t;
