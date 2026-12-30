let suggest_variable:
  (~lookahead: bool=?, ~prefix: string=?, Language.Info.t) =>
  list(TyDiSuggestion.t);
