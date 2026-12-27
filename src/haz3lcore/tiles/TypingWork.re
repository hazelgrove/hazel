/* Count visits in the walks themselves. Like Segment.tiles_remolded,
   this is cumulative. A synchronous read takes the difference from its
   starting value, even across int wraparound. No editor owns the count. */
let total = ref(0);
let add = n => total := total^ + n;
