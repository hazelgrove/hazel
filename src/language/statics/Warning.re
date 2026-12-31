open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type warning_pat =
  | UnusedVar(string);
//  | ShadowedVar(string, string)

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type list_item =
  | Pat(warning_pat);

let var_is_unused = (co_ctx, name): list(list_item) =>
  String.is_prefix(name, ~prefix="_")
  || CoCtx.contains_hole(co_ctx)
  || Option.is_some(VarMap.lookup(co_ctx, name))
    ? [] : [Pat(UnusedVar(name))];
