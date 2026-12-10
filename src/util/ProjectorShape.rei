include (module type of {
  include Sexplib.Std;
});
include (module type of {
  include Ppx_yojson_conv_lib.Yojson_conv.Primitives;
});
[@deriving (show({with_path: false}), sexp, yojson)]
type vertical =
  | Inline
  | Tab(int)
  | Block(int);
[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  horizontal: int,
  vertical,
};
let inline: int => t;
let default: t;
[@deriving (show({with_path: false}), sexp, yojson)]
type shape = t;
module Map: {
  [@deriving (show({with_path: false}), sexp, yojson)]
  type t = Id.Map.t(shape);
  let empty: t;
  let lookup: (Id.t, t) => shape;
};
