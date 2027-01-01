open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type warning_pat =
  | UnusedVar(string);
//  | ShadowedVar(string, string)

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type list_item =
  | Pat(warning_pat);

let var_is_unused = (co_ctx: CoCtx.t, name): list(list_item) =>
  String.is_prefix(name, ~prefix="_")
  || co_ctx.has_hole
  || CoCtx.contains(co_ctx, name)
    ? [] : [Pat(UnusedVar(name))];
