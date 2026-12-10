include (module type of {
  include Bigint;
});
include (module type of {
  include Ppx_yojson_conv_lib.Yojson_conv.Primitives;
});
let t_of_yojson: Yojson.Safe.t => t;
let yojson_of_t: t => Yojson.Safe.t;
