/* How deep types are unfolded inside one another, and the limit on it. */

/* Kept with a recursive type: whether unfolding it has come to the limit. From
   then on it counts as unknown, and has the error, without being unfolded. */
type reached;
let reached_none: unit => reached;

/* A step of unfolding [of_], or [otherwise] past the limit. [levels]: how many
   types it is inside of since the last step. */
let one_more:
  (~levels: int=?, ~of_: reached=?, ~otherwise: unit => 'a, unit => 'a) => 'a;

/* What is found, and whether a step on the way was not taken because the type
   around it had come to the limit. That is no answer to keep: from elsewhere
   the limit is further down. */
let or_refused: (unit => 'a) => ('a, bool);
/* How many steps were not taken so far. */
let refused: ref(int);

/* What is kept for good otherwise, for what cannot be told so. */
let kept_until_refused: (unit => 'a, unit) => 'a;

/* Whether a type has come to the limit that statics has not marked yet. */
let is_unmarked: ref(bool);

/* How many levels can be inside one another. Only tests set it. */
let limit: ref(int);
let default_limit: int;

/* For tests: the most levels so far, and how many types came to the limit. */
let deepest: ref(int);
let stopped: ref(int);
