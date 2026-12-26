/* A float's identity: its bits, with every NaN taken as one. `0.0` and
   `-0.0` differ. */
let bits: float => int64;

/* Whether two floats have the same `bits`. */
let same: (float, float) => bool;

/* Floats in worker messages must retain their type through Marshal. */
[@deriving (sexp, yojson, eq)]
type t = {f: float};
let pp: (Stdlib.Format.formatter, t) => unit;
