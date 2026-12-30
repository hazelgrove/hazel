let suggest_variable:
  (~prefix: string=?, ~is_ap_head: bool=?, Language.Info.t) =>
  list(TyDiSuggestion.t);
let suggest_lookahead_variable:
  (~prefix: string=?, Language.Info.t) => list(TyDiSuggestion.t);
