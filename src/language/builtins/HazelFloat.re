/* See HazelFloat.rei. Everything here is defined from comparisons,
   truncation and the sign bit, not from a library's round/min/max. */

let round = (x: float): float =>
  if (!Float.is_finite(x)) {
    x;
  } else {
    /* x -. trunc(x) is exact for every finite float, so the tie test is
       exact too: 0.49999999999999994 stays below 0.5, and every float at or
       above 2^52 is already an integer with a zero remainder. */
    let r = Float.round_towards_zero(x);
    let r = Float.(abs(x -. r) >= 0.5) ? r +. Float.copysign(1., x) : r;
    /* Keep the sign when the result is zero: round(-0.4) = -0. */
    Float.copysign(r, x);
  };

let min = (a: float, b: float): float =>
  if (Float.is_nan(a)) {
    a;
  } else if (Float.is_nan(b)) {
    b;
  } else if (Float.(a < b)) {
    a;
  } else if (Float.(b < a)) {
    b;
  } else if (Float.ieee_negative(a)) {
    /* Equal, so the only possible difference is the sign of a zero. */
    a;
  } else {
    b;
  };

let max = (a: float, b: float): float =>
  if (Float.is_nan(a)) {
    a;
  } else if (Float.is_nan(b)) {
    b;
  } else if (Float.(a > b)) {
    a;
  } else if (Float.(b > a)) {
    b;
  } else if (Float.ieee_negative(a)) {
    b;
  } else {
    a;
  };

let clamp = (x: float, ~lo: float, ~hi: float): float => {
  let (lo, hi) = (min(lo, hi), max(lo, hi));
  min(hi, max(lo, x));
};
