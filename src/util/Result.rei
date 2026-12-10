include (module type of {
  include Base.Result;
});
module Syntax: {
  let ( let* ): (t('a, 'b), 'a => t('c, 'b)) => t('c, 'b);
  let (let+): (t('a, 'b), 'a => 'c) => t('c, 'b);
};
module Serialization: {
  [@deriving (show, sexp, yojson)]
  type persistent('a, 'b) =
    | Ok('a)
    | Error('b);
  let to_persistent: t('a, 'b) => persistent('a, 'b);
  let of_persistent: persistent('a, 'b) => t('a, 'b);
};
let pp:
  (
    (Ppx_deriving_runtime.Format.formatter, 'a) => unit,
    (Ppx_deriving_runtime.Format.formatter, 'b) => unit,
    Ppx_deriving_runtime.Format.formatter,
    t('a, 'b)
  ) =>
  unit;
let t_of_yojson:
  (
    Ppx_yojson_conv_lib.Yojson.Safe.t => 'a,
    Ppx_yojson_conv_lib.Yojson.Safe.t => 'b,
    Ppx_yojson_conv_lib.Yojson.Safe.t
  ) =>
  t('a, 'b);
let yojson_of_t:
  (
    'a => Ppx_yojson_conv_lib.Yojson.Safe.t,
    'b => Ppx_yojson_conv_lib.Yojson.Safe.t,
    t('a, 'b)
  ) =>
  Ppx_yojson_conv_lib.Yojson.Safe.t;
