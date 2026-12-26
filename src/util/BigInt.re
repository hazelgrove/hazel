include Bigint;
include Ppx_yojson_conv_lib.Yojson_conv.Primitives;

let to_int_saturating = n =>
  switch (to_int(n)) {
  | Some(i) => i
  | None => Bigint.(n < zero) ? Int.min_value : Int.max_value
  };

let t_of_yojson = (json): t => {
  let str = string_of_yojson(json);
  of_string_opt(str) |> OptUtil.get_or_fail("Invalid JSON for BigInt");
};

let yojson_of_t = (int): Yojson.Safe.t => {
  yojson_of_string(to_string(int));
};
