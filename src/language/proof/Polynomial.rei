/* Polynomials with integer coefficients over numbered unknowns, kept in a
   normal form: two are `equal` exactly when they are the same polynomial, and
   then they have the same value in every commutative ring, whatever the
   unknowns stand for. Int is such a ring, and so is SInt, whose arithmetic
   wraps around; the naturals are part of one. */
type t;

let const: Util.Bigint.t => t;
let unknown: int => t;
let add: (t, t) => t;
let sub: (t, t) => t;
let neg: t => t;

/* None when the result would be too large to work out while the user waits. */
let mul: (t, t) => option(t);
/* None also when the exponent is negative. */
let pow: (t, Util.Bigint.t) => option(t);

/* The value of a polynomial with no unknowns left in it. */
let to_const: t => option(Util.Bigint.t);
let equal: (t, t) => bool;
