open Sexplib.Std;
open Ppx_yojson_conv_lib.Yojson_conv;

[@deriving (show({with_path: false}), sexp, yojson)]
type t_('a) = list((Var.t, 'a));

let empty = [];

let extend = (ctx, xa) => {
  [xa, ...ctx];
};

let lookup = (ctx, x) => List.Assoc.find(~equal=Var.equal, ctx, x);

let contains = (ctx, x) => List.Assoc.mem(~equal=Var.equal, ctx, x);

let filter = (f, xs) => List.filter(~f, xs);

let to_list = ctx => ctx;

let rec update = (ctx: t_('a), name: Var.t, f: 'a => 'a): t_('a) =>
  switch (ctx) {
  | [] => []
  | [(k, v), ...ctx] =>
    if (Var.equal(name, k)) {
      [(k, f(v)), ...ctx];
    } else {
      [(k, v), ...update(ctx, name, f)];
    }
  };
