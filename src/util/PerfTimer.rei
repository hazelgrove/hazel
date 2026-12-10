/* Wall-clock phase timers: `time(label, f)` adds f's duration to `label`'s
   total. Dependency-free (Date.now), so any layer can report. */

let time: (string, unit => 'a) => 'a;
/* Adds a duration measured elsewhere, in milliseconds. */
let record: (string, float) => unit;

/* The totals, largest first: "statics 312ms×2 | edit 205ms×1". */
let summary: unit => string;
let reset: unit => unit;
/* `summary`, then `reset`. */
let take_summary: unit => string;
