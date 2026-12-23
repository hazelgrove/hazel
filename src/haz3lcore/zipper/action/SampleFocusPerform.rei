let update:
  (Zipper.t, Language.Sample.Focus.t => Language.Sample.Focus.t) => Zipper.t;
let clear_pending_probe_cursor: Zipper.t => Zipper.t;
/* As update, for a move of the focus by hand, which ends a request to move
   it. */
let move_by_hand:
  (Zipper.t, Language.Sample.Focus.t => Language.Sample.Focus.t) => Zipper.t;
let update_pinned_call:
  (Zipper.t, option(Language.CallStack.t) => option(Language.CallStack.t)) =>
  Zipper.t;
let capture:
  (Zipper.t, Language.Sample.Capture.t, option(Util.Id.t)) => Zipper.t;
/* Move the focus along the sightline; -1 is the top level, outside all
   calls. */
let set_index: (Zipper.t, int) => Zipper.t;
/* The focus on the pinned call, with nothing remembered; as after Step into. */
let focus_on_pinned:
  (Language.CallStack.t, Language.Sample.Focus.t) => Language.Sample.Focus.t;
let toggle_pin_call: (Zipper.t, Language.CallStack.t) => Zipper.t;
let reset: Zipper.t => Zipper.t;
let resolve_pending_focus:
  (Zipper.t, list(Language.Sample.t), Language.CallStack.t) => Zipper.t;
let go: (Zipper.t, Action.sample_focus) => Zipper.t;
