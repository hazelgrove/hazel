/* The function with its last results kept: a few of large programs, many of
   small ones. [is_large] tells of a new entry's key and value which it is */
let by_size: (~is_large: ('a, 'b) => bool, 'a => 'b, 'a) => 'b;
let is_large: Segment.t => bool;
