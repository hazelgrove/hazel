/* Hazel's own float semantics for the operations where the usual libraries
   disagree (Stdlib.Float vs Core.Float), pinned here so Hazel's behaviour
   does not depend on which one happens to be in scope. */

/* Round to the nearest integer, ties away from zero. nan, the infinities
   and signed zeros are returned unchanged; a result of zero keeps the sign
   of the argument (round(-0.4) = -0.). */
let round: float => float;

/* IEEE 754-2019 minimum / maximum: nan if either argument is nan, and
   -0. < +0. regardless of argument order. */
let min: (float, float) => float;
let max: (float, float) => float;

/* Clamp x into the interval between lo and hi, using min/max above. The
   bounds are ordered defensively, so swapped bounds still give a value in
   the interval; a nan value or bound gives nan. */
let clamp: (float, ~lo: float, ~hi: float) => float;
