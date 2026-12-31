let suggest_variable:
  (~lookahead: bool=?, ~prefix: string=?, Language.Info.t) =>
  list(TyDiSuggestion.t);

module For_testing: {
  open Language;
  let possible_constructor: (Ctx.t, Typ.t, string, Typ.t) => bool;
  let accepts: (~pattern: bool, Ctx.t, string, Typ.t) => bool;
};
