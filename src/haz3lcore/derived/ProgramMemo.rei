/* The function with its last results kept: a few of large programs, many of
   small ones. Each key holds the context and the exact program. */
type key('a) = ('a, Segment.t);
let by_size: (key('a) => 'b, key('a)) => 'b;
let is_large: Segment.t => bool;

/* On a miss, give the builder the previous result if it is still here.
   The result for a key must be the same with or without that hint. */
let incremental:
  ((option('b), key('a)) => 'b, ~previous: key('a)=?, key('a)) => 'b;
let small_bound: int;
let large_bound: int;

/* Pass a hint through on misses without retaining it in the key or value. */
let hinted: (~is_large: ('a, 'b) => bool, ('hint, 'a) => 'b, 'hint, 'a) => 'b;
