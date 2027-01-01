open Sexplib.Std;
open Ppx_yojson_conv_lib.Yojson_conv;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t_('a) = list((string, 'a));

let empty = [];

let extend = (ctx, xa) => {
  [xa, ...ctx];
};

let lookup = (ctx, x) => List.Assoc.find(~equal=String.equal, ctx, x);

let contains = (ctx, x) => List.Assoc.mem(~equal=String.equal, ctx, x);

let filter = (f, xs) => List.filter(~f, xs);

[@for_tests]
let to_list = ctx => ctx;
