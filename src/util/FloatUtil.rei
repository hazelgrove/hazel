/* A float's identity: its bits, with every NaN taken as one. `0.0` and
   `-0.0` differ. */
let bits: float => int64;

/* Whether two floats have the same `bits`. */
let same: (float, float) => bool;
