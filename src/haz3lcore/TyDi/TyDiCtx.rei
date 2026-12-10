let bound_constructors:
  (
    TyDiSuggestion.strategy_common => TyDiSuggestion.strategy,
    Language.Typ.t,
    Language.Ctx.t
  ) =>
  list(TyDiSuggestion.t);
let suggest_variable: Language.Info.t => list(TyDiSuggestion.t);
let suggest_lookahead_variable: Language.Info.t => list(TyDiSuggestion.t);
