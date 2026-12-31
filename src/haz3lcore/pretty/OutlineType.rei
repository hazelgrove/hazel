/* [ty] is named once, in its enclosing type, by Naming.called_applied. */
let make:
  (
    ~compare: bool=?,
    ~modules: bool=?,
    ~search: bool=?,
    ~reveal: Language.Id.Set.t=?,
    ~settings: ExpToSegment.Settings.t,
    ~ctx: Language.Ctx.t,
    Language.Typ.t
  ) =>
  ValueOutline.node((Language.Ctx.t, Language.Typ.t));
