let bound_constructors:
  (
    TyDiSuggestion.strategy_common => TyDiSuggestion.strategy,
    Language.Typ.t,
    Language.Ctx.t
  ) =>
  list(TyDiSuggestion.t);
let named_fields:
  (Language.Ctx.t, Language.Typ.t) => list((string, Language.Typ.t));
let named_fields_cached:
  (Language.Ctx.t, Language.Typ.t) => list((string, Language.Typ.t));
let fields_memo:
  (unit, Language.Ctx.t, Language.Typ.t) => list((string, Language.Typ.t));
let suggest_variable:
  (
    ~prefix: string=?,
    ~fields: (Language.Ctx.t, Language.Typ.t) =>
             list((string, Language.Typ.t))
             =?,
    Language.Info.t
  ) =>
  list(TyDiSuggestion.t);
let suggest_lookahead_variable:
  (
    ~prefix: string=?,
    ~fields: (Language.Ctx.t, Language.Typ.t) =>
             list((string, Language.Typ.t))
             =?,
    Language.Info.t
  ) =>
  list(TyDiSuggestion.t);
