/* Gesture-keyed one-shot horizontal scroll for Left/Right sample navigation:
   `capture` records the target sample at keydown, and `take` gives that render
   its scroll to run after the displays have been placed and
   before the menu anchors are read. It never fires on unrelated
   re-renders. Vertical shifts are RefractorShift's.

   Without `~scope`, the target is the sample beside the caret. Probe-level
   navigation passes `~scope` (the probe's DOM id) and `~sample_id`, since
   that probe need not be beside the caret. */
let capture: (~scope: string=?, ~sample_id: int=?, unit) => unit;
/* Keep the indicated sample at its screen position across a view toggle. */
let preserve: (~scope: string=?, unit) => unit;
/* Undo or redo can move the sample while its probe retains focus. */
let restore_focus: unit => unit;
/* On a focus change, also reveal a newly clipped sample in a drawer. */
let take: (~focused: bool) => option(unit => unit);

/* How far to scroll sideways to bring a sample spanning [el_left, el_right]
   into a comfort band of the viewport [vp_left, vp_right], with minimal
   motion; zero if it is there. */
let horizontal_delta:
  (~vp_left: float, ~vp_right: float, ~el_left: float, ~el_right: float) =>
  float;
