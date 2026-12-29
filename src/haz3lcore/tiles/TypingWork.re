/* Count visits in the walks themselves. Like Segment.tiles_remolded,
   this is cumulative. A synchronous read takes the difference from its
   starting value, even across int wraparound. No editor owns the count. */
let total = ref(0);
let add = n => total := total^ + n;

let cut_checks = ref(0);
let check_cut = () => {
  incr(cut_checks);
  add(1);
};

/* Run exactly the same key with no previous reading to consult.
   Nested checks restore their caller's mode even on a refused key. */
let reuse = ref(true);
let incremental = () => reuse^;
let from_scratch = f => {
  let saved = reuse^;
  reuse := false;
  Fun.protect(f, ~finally=() => reuse := saved);
};
