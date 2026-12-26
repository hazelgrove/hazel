/* The function with its last results kept: a few of large programs, many of
   small ones. [segment] selects the program in the key */
let by_size: (~segment: 'a => Segment.t, 'a => 'b, 'a) => 'b;
let is_large: Segment.t => bool;

/* On a miss, give the builder the previous result if it is still here.
   The result for a key must be the same with or without that hint. */
let incremental:
  (~segment: 'a => Segment.t, (option('b), 'a) => 'b, ~previous: 'a=?, 'a) =>
  'b;
let small_bound: int;
let large_bound: int;

/* Pass a hint through on misses without retaining it in the key or value. */
let hinted: (~is_large: ('a, 'b) => bool, ('hint, 'a) => 'b, 'hint, 'a) => 'b;
