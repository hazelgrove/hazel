let free_variables:
  (Language.Typ.t, Language.Ctx.t, Language.CoCtx.t) => list(TyDiSuggestion.t);
let bound_variables:
  (Language.Typ.t, Language.Ctx.t) => list(TyDiSuggestion.t);
let bound_livelits:
  (Language.Typ.t, Language.Ctx.t) => list(TyDiSuggestion.t);
let bound_constructors:
  (
    TyDiSuggestion.strategy_common => TyDiSuggestion.strategy,
    Language.Typ.t,
    Language.Ctx.t
  ) =>
  list(TyDiSuggestion.t);
let bound_aps: (Language.Typ.t, Language.Ctx.t) => list(TyDiSuggestion.t);
let bound_constructor_aps:
  (
    TyDiSuggestion.strategy_common => TyDiSuggestion.strategy,
    Language.Typ.t,
    Language.Ctx.t
  ) =>
  list(TyDiSuggestion.t);
let bound_qualified:
  (Language.Typ.t, Language.Ctx.t) => list(TyDiSuggestion.t);
let bound_qualified_aps:
  (Language.Typ.t, Language.Ctx.t) => list(TyDiSuggestion.t);
let typ_context_entries: Language.Ctx.t => list(TyDiSuggestion.t);
let suggest_variable: Language.Info.t => list(TyDiSuggestion.t);
let suggest_lookahead_variable: Language.Info.t => list(TyDiSuggestion.t);
