/* Set when a projector commits new syntax (a livelit gesture, a slider, a
   checkbox): a discrete edit rather than a keystroke in a burst of typing,
   so the statics debounce should not delay it. Set by ProjectorPerform,
   consumed by the debounce. */
let projector_commit: ref(bool);
