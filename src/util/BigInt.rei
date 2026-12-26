/* Bigint, with JSON converters (as a decimal string). */

include (module type of {
  include Bigint;
});

/* For operations that already clamp to a smaller interval, such as a
   byte or an offset in a string. */
let to_int_saturating: t => int;

let t_of_yojson: Yojson.Safe.t => t;
let yojson_of_t: t => Yojson.Safe.t;
