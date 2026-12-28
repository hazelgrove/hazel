let suggest_variable:
  (~prefix: string=?, Language.Info.t) => list(TyDiSuggestion.t);
let suggest_lookahead_variable:
  (~prefix: string=?, Language.Info.t) => list(TyDiSuggestion.t);
/* Direct suggestions followed by lookahead in the same scope. */
let suggest: (~prefix: string=?, Language.Info.t) => list(TyDiSuggestion.t);
