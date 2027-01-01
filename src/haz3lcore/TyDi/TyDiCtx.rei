/* Check a proposed type callee against its written argument groups. */
let applied_type_fits:
  (Language.Statics.Map.t, Language.Info.typ, Language.Typ.t) => bool;

let applied_type_ctx:
  (~prefix: option(string), Language.Statics.Map.t, Language.Info.typ) =>
  Language.Ctx.t;

let type_fits:
  (
    ~scope: Language.Ctx.t,
    ~is_ap_head: bool,
    ~kind: Language.TypKind.t=?,
    Language.TypExpectation.t,
    Language.Typ.t
  ) =>
  bool;

let suggest_variable:
  (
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
