type type_ap_step;

/* Enclosing type applications around a callee (through parentheses and
   projectors), innermost first, with the outermost expectation. */
let type_application:
  (Language.Statics.Map.t, Language.Info.typ) =>
  (list(type_ap_step), Language.TypExpectation.t);

let type_fits:
  (
    ~scope: Language.Ctx.t,
    ~is_ap_head: bool,
    ~args: list(type_ap_step)=?,
    ~kind: Language.TypKind.t=?,
    Language.TypExpectation.t,
    Language.Typ.t
  ) =>
  bool;

let suggest_variable:
  (
    ~info_map: Language.Statics.Map.t=?,
    ~lookahead: bool=?,
    ~prefix: string=?,
    ~is_ap_head: bool=?,
    ~allow_tuple: unit => bool=?,
    Language.Info.t
  ) =>
  list(TyDiSuggestion.t);

module For_testing: {
  open Language;
  let possible_constructor: (Ctx.t, Typ.t, string, Typ.t) => bool;
  let accepts: (~pattern: bool, Ctx.t, string, Typ.t) => bool;
};
