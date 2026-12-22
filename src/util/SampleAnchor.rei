/* Gesture-keyed one-shot horizontal scroll for Left/Right sample navigation:
   `capture` records the target sample at keydown, and `consume` after the
   next render scrolls it into a comfort band. It never fires on unrelated
   re-renders. Vertical shifts are RefractorShift's.

   Without `~scope`, the target is the sample beside the caret. Probe-level
   navigation passes `~scope` (the probe's DOM id) and `~sample_id`, since
   that probe need not be beside the caret. */
let capture: (~scope: string=?, ~sample_id: int=?, unit) => unit;
let consume: unit => unit;
