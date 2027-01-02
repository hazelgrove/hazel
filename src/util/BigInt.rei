/* Bigint, with JSON converters (as a decimal string). */

include (module type of {
  include Bigint;
});

let t_of_yojson: Yojson.Safe.t => t;
let yojson_of_t: t => Yojson.Safe.t;
