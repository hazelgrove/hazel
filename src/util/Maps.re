open Ppx_yojson_conv_lib.Yojson_conv.Primitives;

module StringKey = {
  [@deriving (show({ with_path: false }), sexp, yojson)]
  type t = string;
  type comparator_witness = String.comparator_witness;
  let comparator = String.comparator;
};
module StringMap = MapUtil.Make(StringKey);
