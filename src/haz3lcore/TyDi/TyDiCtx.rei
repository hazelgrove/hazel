let suggest_variable:
  (~lookahead: bool=?, ~prefix: string=?, Language.Info.t) =>
  list(TyDiSuggestion.t);

/* Whether a name can be used as a term where the type is expected. */
let accepts_name:
  (
    ~pattern: bool,
    ~ap_result: option(Language.Info.application),
    Language.Ctx.t,
    string,
    Language.Typ.t
  ) =>
  bool;

module For_testing: {
  open Language;
  let possible_constructor: (Ctx.t, Typ.t, string, Typ.t) => bool;
  let accepts: (~pattern: bool, Ctx.t, string, Typ.t) => bool;
};
