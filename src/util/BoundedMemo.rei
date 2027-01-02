/* Bounded LRU memo tables for structural keys such as whole programs.
   The hash must agree on keys equal under Poly.compare. Use a custom hash
   for keys of which the default sees too little. A zero bound disables storage.
   [general] caches exceptions as Core.Memo.general does. */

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

/* Miss supplies a commit for a completed computation. Dropping it takes
   no space. Another check can fill the same key before the commit. */
type lookup('v) =
  | Hit('v)
  | Miss('v => unit);
let lookup_by_size:
  (
    ~hash: 'a => int,
    ~small: int,
    ~large: int,
    ~is_large: ('a, 'b) => bool,
    'a
  ) =>
  lookup('b);
