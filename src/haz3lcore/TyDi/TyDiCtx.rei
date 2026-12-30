let suggest_variable:
  (~prefix: string=?, ~is_ap_head: bool=?, Language.Info.t) =>
  list(TyDiSuggestion.t);
let suggest_lookahead_variable:
  (~prefix: string=?, ~allow_bare_tuple: bool=?, Language.Info.t) =>
  list(TyDiSuggestion.t);
