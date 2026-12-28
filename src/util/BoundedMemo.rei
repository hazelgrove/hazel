/* Bounded LRU memo tables for structural keys such as whole programs.
   [hash], as cheap as Stdlib.Hashtbl.hash and equal for equal keys, is for
   keys of which the default sees too little. */

let general: (~hash: 'a => int=?, ~bound: int, 'a => 'b, 'a) => 'b;

/* Partition entries between two bounded LRU tables so a few large programs
   cannot be evicted by many small ones (or crowd them out). [is_large] is
   asked of a new entry's key and value, never on a hit. */
let by_size:
  (
    ~hash: 'a => int=?,
    ~small: int,
    ~large: int,
    ~is_large: ('a, 'b) => bool,
    'a => 'b,
    'a
  ) =>
  'b;
