/* The function with its last results kept: a few of large programs, many of
   small ones. [is_large] tells of a new entry's key and value which it is */
let by_size: (~is_large: ('a, 'b) => bool, 'a => 'b, 'a) => 'b;
let is_large: Segment.t => bool;

/* On a miss, give the builder the previous result if it is still here.
   The result for a key must be the same with or without that hint. */
let incremental:
  (
    ~is_large: ('a, 'b) => bool,
    (option('b), 'a) => 'b,
    ~previous: 'a=?,
    'a
  ) =>
  'b;
let small_bound: int;
let large_bound: int;

/* Pass a hint through on misses without retaining it in the key or value. */
let hinted: (~is_large: ('a, 'b) => bool, ('hint, 'a) => 'b, 'hint, 'a) => 'b;
