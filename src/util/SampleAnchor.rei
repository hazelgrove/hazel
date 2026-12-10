/* Gesture-keyed one-shot scroll for Left/Right sample navigation: `capture`
   records the target sample's position at keydown, and `consume` after the
   next render scrolls to keep it under the eye vertically and within a
   comfort band horizontally. It never fires on unrelated re-renders.

   Without `~scope`, the target is the sample beside the caret. Probe-level
   navigation passes `~scope` (the probe's DOM id) and `~sample_id`, since
   that probe need not be beside the caret. */
let capture: (~scope: string=?, ~sample_id: int=?, unit) => unit;
let consume: unit => unit;
