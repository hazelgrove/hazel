/* `ipow(base, exponent)` by repeated squaring; wraps on overflow. Backs
   Hazel's `**` on ints. Expects a non-negative exponent. */
let ipow: (int, int) => int;
