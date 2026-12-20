/* Whether a and b are the same value, by a structural hash of each that is
   remembered per object. */
let same: ('a, 'a) => bool;
let hash_of: 'a => option((int, int));

/* A memo of answers about pairs of objects, weakly keyed by the first. */
module Pairs: {
  type t;
  let create: unit => t;
  let find: (t, 'a, 'a) => option(bool);
  let add: (t, 'a, 'a, bool) => unit;
};
