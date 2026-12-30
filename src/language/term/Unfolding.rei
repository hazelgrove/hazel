/* How deep types are unfolded inside one another, and the limit on it. */

/* A step of unfolding a type, or [otherwise] past the limit. */
let one_more: (~otherwise: unit => 'a, unit => 'a) => 'a;

/* What is kept for good, made anew once a type has come to the limit. */
let kept_until_stopped: (unit => 'a, unit) => 'a;

/* Whether a type has come to the limit that statics has not marked yet. */
let is_unmarked: ref(bool);

/* How many steps can be inside one another. Only tests set it. */
let limit: ref(int);
let default_limit: int;

/* For tests: the most steps so far that were inside one another, and how many
   types have come to the limit. */
let deepest: ref(int);
let stopped: ref(int);
