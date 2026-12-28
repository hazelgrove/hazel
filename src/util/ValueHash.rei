/* Whether a and b are the same value, by a structural hash of each that is
   remembered per object. */
let same: ('a, 'a) => bool;
let hash_of: 'a => option((int, int));
